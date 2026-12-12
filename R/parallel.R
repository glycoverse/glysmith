.initialize_workers <- function(profile, workers) {
  # Load the same checkout under devtools, or the installed package otherwise.
  source_dir <- NULL
  if (
    "pkgload" %in% loadedNamespaces() && pkgload::is_dev_package("glysmith")
  ) {
    source_dir <- getNamespaceInfo(asNamespace("glysmith"), "path")
  }
  libs <- .libPaths()
  mirai::everywhere(
    {
      .libPaths(libs)
      if (is.null(source_dir)) {
        loadNamespace("glysmith")
      } else {
        pkgload::load_all(
          source_dir,
          helpers = FALSE,
          quiet = TRUE,
          attach_testthat = FALSE
        )
      }
      # Register S4 methods before inspecting an experiment on a fresh worker.
      loadNamespace("glyexp")
      # A long local prefix can delay collection well past actual readiness.
      as.numeric(Sys.time())
    },
    libs = libs,
    source_dir = source_dir,
    .min = workers,
    .compute = profile
  )
}

.await_workers <- function(setup) {
  times <- mirai::collect_mirai(setup)
  for (result in times) {
    if (mirai::is_error_value(result)) {
      cli::cli_abort(
        "Could not initialize a glysmith worker: {as.character(result)}"
      )
    }
  }
  max(unlist(times, use.names = FALSE))
}

.submit_node <- function(node, wire, group_col, seed, rng, profile) {
  mirai::mirai(
    {
      # Preserve the caller's RNG kinds for steps with their own explicit seed.
      set.seed(seed, rng[[1L]], rng[[2L]], rng[[3L]])
      .evaluate_node(node, wire, group_col)
    },
    .evaluate_node = .evaluate_node,
    node = node,
    wire = wire,
    group_col = group_col,
    seed = seed,
    rng = rng,
    .compute = profile
  )
}

# A constructor can retain its entire upstream route. Only its local
# bindings referenced by the callback are analysis settings.
.step_bindings <- function(fn, for_cache = FALSE) {
  env <- environment(fn)
  refs <- all.names(body(fn))
  keys <- intersect(refs, ls(env))
  if (for_cache) {
    # Never run a lazy user expression (e.g. a random draw) just to look
    # for a hit. The real evaluation will resolve it under the node seed.
    for (key in keys[rlang::env_binding_are_lazy(env, keys)]) {
      expr <- do.call("substitute", list(as.name(key), env))
      if (is.call(expr) && !rlang::is_call(expr, "::")) {
        stop("Unevaluated expression")
      }
    }
  }
  values <- mget(keys, envir = env, inherits = FALSE)
  if ("..." %in% refs && exists("...", env, inherits = FALSE)) {
    values$... <- eval(quote(list(...)), env)
  }
  values
}

.worker_step <- function(step) {
  env <- environment(step$run)
  if (is.null(env) || !identical(parent.env(env), asNamespace("glysmith"))) {
    return(step)
  }
  # Resolve lazy constructor arguments in the caller before serialization.
  for (fn in list(step$run, step$condition, step$report)) {
    if (is.function(fn) && identical(environment(fn), env)) {
      .step_bindings(fn)
    }
  }
  if (exists("predicates", env, inherits = FALSE)) {
    # R serializes the global environment by name. Capture referenced values
    # on a private copy so the original blueprint can still be reused.
    env <- rlang::env_clone(env)
    env$predicates <- lapply(env$predicates, function(predicate) {
      if (!identical(rlang::quo_get_env(predicate), globalenv())) {
        return(predicate)
      }
      keys <- intersect(
        all.names(rlang::quo_get_expr(predicate)),
        ls(globalenv(), all.names = TRUE)
      )
      values <- mget(keys, envir = globalenv(), inherits = FALSE)
      rlang::quo_set_env(predicate, list2env(values, parent = globalenv()))
    })
    environment(step$run) <- env
  }
  step
}
