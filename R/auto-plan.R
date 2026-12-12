# Simulate .run_nodes() from the first split. Each completed task puts its
# children ahead of any waiting siblings, even if only one branch remains.
.auto_schedule <- function(children, ready, duration, workers) {
  running <- integer()
  finish <- numeric()
  now <- 0
  while (length(ready) || length(running)) {
    while (length(ready) && length(running) < workers) {
      i <- ready[[1L]]
      ready <- ready[-1L]
      running <- c(running, i)
      finish <- c(finish, now + duration[[i]])
    }
    done <- which.min(finish)
    now <- finish[[done]]
    ready <- c(children[[running[[done]] + 1L]], ready)
    running <- running[-done]
    finish <- finish[-done]
  }
  now
}

# Parents are in blueprint order, with zero denoting the input experiment.
# All timings are in seconds. A supplied setup estimate means a new pool.
.auto_plan <- function(
  parents,
  duration,
  limit,
  input_mb,
  setup = NULL,
  remote = NULL
) {
  serial <- sum(duration)
  local_plan <- function(reason, parallel = NA_real_) {
    list(
      workers = 1L,
      reason = reason,
      serial = serial,
      parallel = parallel,
      saving = 0
    )
  }
  if (
    length(duration) != length(parents) ||
      !is.finite(serial) ||
      any(duration < 0)
  ) {
    serial <- NA_real_
    return(local_plan("insufficient timing history"))
  }
  # Keep empty groups for leaves. children[[1]] contains the root routes.
  children <- split(
    seq_along(parents),
    factor(parents, levels = 0:length(parents))
  )
  ready <- children[[1L]]
  prefix <- 0
  while (length(ready) == 1L) {
    prefix <- prefix + duration[[ready]]
    ready <- children[[ready + 1L]]
  }
  if (!length(ready)) {
    return(local_plan("linear blueprint"))
  }
  limit <- min(limit, 4L, sum(lengths(children) == 0L))
  if (limit < 2L) {
    return(local_plan("worker limit"))
  }

  cold <- !is.null(setup)
  # Workers can load packages while the prefix runs in the calling process.
  overhead <- if (cold) {
    setup[["spawn"]] + max(0, setup[["init"]] - prefix) + setup[["close"]]
  } else {
    0
  }
  margin <- max(if (cold) 2 else 0.5, 0.15 * serial)
  work <- serial - prefix
  path <- numeric(length(parents))
  for (i in rev(seq_along(parents))) {
    path[i] <- duration[[i]] + max(0, path[children[[i + 1L]]])
  }
  # Discard counts that cannot cover the margin even with ideal load balance.
  counts <- 2L:limit
  bound <- pmax(max(path[ready]), work / counts)
  counts <- counts[work - bound > overhead + margin]
  if (!length(counts)) {
    return(local_plan("insufficient parallel work"))
  }

  times <- vapply(
    counts,
    function(k) {
      # Estimate contention, dispatch and data transfer for unobserved steps.
      penalty <- 1.35 + 0.15 * (k - 2L)
      cost <- penalty * duration + 0.02 + 0.025 * input_mb
      if (!cold && !is.null(remote)) {
        known <- is.finite(remote) & remote >= 0
        cost[known] <- remote[known]
      }
      # Allow one extra second for first use of step-specific packages.
      prefix +
        overhead +
        as.numeric(cold) +
        .auto_schedule(children, ready, cost, k)
    },
    numeric(1)
  )
  best <- min(times)
  # Prefer the smallest qualifying count within 5% of the fastest estimate.
  eligible <- which(serial - times > margin & times <= 1.05 * best)
  if (!length(eligible)) {
    return(local_plan("estimated savings below margin", best))
  }
  i <- eligible[[1L]]
  list(
    workers = counts[[i]],
    reason = "estimated savings exceed margin",
    serial = serial,
    parallel = best,
    saving = serial - times[[i]]
  )
}
