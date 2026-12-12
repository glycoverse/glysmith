# Timing keys intentionally ignore some data and seeds. Result keys need
# the complete input lineage and the values actually used by each callback.
.cache_key <- function(step, parent) {
  if (
    is.null(parent$key) ||
      step$id %in% c("tsne", "umap", "plsda", "oplsda", "logo") ||
      startsWith(step$id, "sig_enrich_")
  ) {
    return(NULL)
  }

  # Failure to fingerprint an option must never prevent the actual step
  # from running or turn a successful analysis into a failure.
  tryCatch(
    {
      callbacks <- lapply(
        list(step$run, step$condition, step$report),
        .cache_callback,
        exp = parent$output$exp,
        id = step$id
      )
      versions <- lapply(step$packages, utils::packageVersion)
      rlang::hash(list(
        parent$key,
        step$id,
        step$connected,
        step$retry,
        step$packages,
        versions,
        callbacks
      ))
    },
    error = function(e) NULL
  )
}

.cache_callback <- function(fn, exp, id) {
  if (is.null(fn)) {
    return(NULL)
  }
  env <- environment(fn)
  if (identical(env, asNamespace("glysmith"))) {
    return(fn)
  }
  if (!identical(parent.env(env), asNamespace("glysmith"))) {
    stop("Unknown step closure")
  }

  args <- .step_bindings(fn, for_cache = TRUE)
  if (is.function(args$motifs)) {
    args$motifs <- .cache_callback(args$motifs, exp, id)
  }
  if ("predicates" %in% names(args)) {
    columns <- if (id == "filter_col") {
      c(".sample", colnames(SummarizedExperiment::colData(exp)))
    } else {
      c(".variable", colnames(SummarizedExperiment::rowData(exp)))
    }
    args$predicates <- lapply(args$predicates, .cache_predicate, columns)
  }
  if (!is.null(args$pro_expr_path)) {
    args$file_hash <- rlang::hash_file(args$pro_expr_path)
  }
  if (!.cache_value(args)) {
    stop("Untracked setting")
  }
  list(body(fn), args)
}

# A closure in a user's environment may read mutable state that is absent
# from its serialized representation. Allow functions from packages only.
.cache_value <- function(x) {
  if (is.function(x)) {
    return(is.primitive(x) || isNamespace(environment(x)))
  }
  if (is.list(x)) {
    return(all(vapply(x, .cache_value, logical(1))))
  }
  is.null(x) || is.atomic(x)
}

# Quosures retain the caller's environment. Store the expression and only
# the external values it reads, never the whole environment or a data mask.
.cache_predicate <- function(predicate, columns) {
  expr <- rlang::quo_get_expr(predicate)
  env <- rlang::quo_get_env(predicate)
  operators <- c(
    "(",
    "!",
    "&",
    "|",
    "==",
    "!=",
    "<",
    ">",
    "<=",
    ">=",
    "%in%",
    "c",
    ":",
    "+",
    "-",
    "*",
    "/",
    "is.na",
    "is.finite"
  )
  inspect <- function(x) {
    if (is.symbol(x)) {
      name <- as.character(x)
      if (name %in% columns) {
        return(NULL)
      }
      return(get(name, env, inherits = TRUE))
    }
    if (!is.call(x)) {
      return(x)
    }
    if (rlang::is_call(x, "$", n = 2L) && is.symbol(x[[3L]])) {
      if (identical(x[[2L]], quote(.env))) {
        return(get(as.character(x[[3L]]), env, inherits = TRUE))
      }
      if (identical(x[[2L]], quote(.data))) return(NULL)
    }
    op <- rlang::call_name(x)
    if (
      !is.symbol(x[[1L]]) ||
        !op %in% operators ||
        !identical(get(op, env, mode = "function"), baseenv()[[op]])
    ) {
      stop("Dynamic filter")
    }
    lapply(rlang::call_args(x), inspect)
  }
  list(expr = rlang::hash(expr), values = inspect(expr))
}
