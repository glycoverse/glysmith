.auto_input_mb <- function(exp) {
  # A delayed or sparse assay may expand to a dense matrix on a worker.
  max(as.numeric(utils::object.size(exp)), 8 * prod(dim(exp))) / 1e6
}

.auto_capacity <- function() {
  if (
    !rlang::is_installed("mirai (>= 2.6.0)") ||
      !requireNamespace("parallelly", quietly = TRUE) ||
      !requireNamespace("ps", quietly = TRUE)
  ) {
    return(NULL)
  }
  tryCatch(
    {
      available <- ps::ps_system_memory()$avail
      # Linux containers may see host-wide MemAvailable in /proc/meminfo.
      files <- c("/sys/fs/cgroup/memory.max", "/sys/fs/cgroup/memory.current")
      if (all(file.exists(files))) {
        limit <- readLines(files[1L], n = 1L)
        if (limit != "max") {
          used <- as.numeric(readLines(files[2L], n = 1L))
          available <- min(available, as.numeric(limit) - used)
        }
      }
      list(cores = parallelly::availableCores(), free_mb = available / 1e6)
    },
    error = function(e) NULL
  )
}

.auto_limit <- function(nodes, exp, pool, mb = .auto_input_mb(exp)) {
  parents <- purrr::map_chr(nodes, "parent")
  leaves <- sum(!names(nodes) %in% parents)
  if (leaves < 2L) {
    return(1L)
  }
  capacity <- .auto_capacity()
  if (
    !isTRUE(is.finite(capacity$cores)) ||
      !isTRUE(is.finite(capacity$free_mb))
  ) {
    return(1L)
  }

  # The shared prefix runs locally. Only downstream steps compete for cores.
  # Children of different cached producers are all ready at time zero.
  parents[!parents %in% names(nodes)] <- "root"
  first <- which(duplicated(parents, fromLast = TRUE))[[1L]]
  ids <- purrr::map_chr(nodes[first:length(nodes)], c("step", "id"))
  threads <- 1L
  if (
    "impute_miss_forest" %in%
      ids ||
      (any(ids %in% c("auto_impute", "preprocess")) && ncol(exp) > 100L)
  ) {
    # missForest delegates to ranger. Zero requests all available threads.
    threads <- suppressWarnings(as.integer(Sys.getenv(
      "R_RANGER_NUM_THREADS",
      getOption("ranger.num.threads", getOption("Ncpus", 2L))
    )))
    if (!isTRUE(threads > 0L)) return(1L)
  }

  # Reserve 25% headroom and one retained result per node. Allow four
  # input-sized buffers per active worker for transfers and working copies.
  available <- capacity$free_mb * 0.75 - length(nodes) * mb
  per_worker <- (if (is.null(pool)) 512 else 128) + 4 * mb
  limit <- min(
    4L,
    leaves,
    pool$workers,
    capacity$cores / threads,
    available / per_worker
  )
  as.integer(max(1, limit))
}
