#' @param .upstream The route supplying input to this step, usually passed by
#'   `|>`. Omit it for the first step of a route. At the top level this step
#'   receives the experiment supplied to [forge_analysis()]. In a [fork()] or
#'   [br()] branch it receives the output of the branch's upstream route.
#' @param ... Must be empty. Supply analysis options by their exact names.
#' @returns A `glysmith_step` when `.upstream` is `NULL`, or a route with
#'   this step connected to its upstream.
