#' Run a single side route
#'
#' The branch starts at the current output. The next outer step also receives
#' that output. Use [fork()] to end a route with multiple siblings.
#' @param .upstream The route supplying both the side route and the next
#'   main-route step. Use `NULL` to create a reusable branch fragment.
#' @param name A label for the branch.
#' @param route One step, sequence, fork or reusable blueprint.
#' @returns A branch for use inside [blueprint()].
#' @examples
#' blueprint(
#'   step_start() |>
#'   br(name = "scores", route = step_pca()) |>
#'   step_dea_limma()
#' )
#' @export
br <- function(.upstream = NULL, name, route) {
  checkmate::assert_string(name, min.chars = 1)
  if (missing(route) || !.connected_route(route)) {
    cli::cli_abort("br() needs a single analytical route.")
  }
  branch <- structure(
    list(name = name, route = route),
    class = "glysmith_branch"
  )
  connect_step(.upstream, branch)
}
