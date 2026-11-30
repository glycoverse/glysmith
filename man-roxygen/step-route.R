#' @param .upstream The route supplying input to this step, usually passed by
#'   `|>`. Begin a complete route with [step_start()]. Omit this argument to
#'   build a branch for [fork()] or [br()].
#' @returns A `glysmith_step` when `.upstream` is `NULL`, or a route with
#'   this step connected to its upstream.
