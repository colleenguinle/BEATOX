#' Launch the BEATOX application
#'
#' Opens the BEATOX Shiny application, which processes microplate
#' data of biochemical assays (proteins, catalase, AChE, GST, SOD, LOOH) from the
#' plate layout to the statistical comparison of experimental
#' conditions.
#'
#' @param launch.browser Logical. Open the application in the default
#'   web browser (default) rather than in the RStudio viewer.
#' @param example Logical. Open the application with the example dataset
#'   already loaded (see [beatox_example()]).
#' @param modules List of the modules of the application, in the order
#'   of the sidebar (default: all the modules of the package, see
#'   [beatox_modules()]). Modules can be removed, reordered or added (see
#'   [beatox_module()] and [add_beatox_module()]).
#' @param ... Other arguments passed to [shiny::runApp()], e.g., `port`
#'   or `host`.
#'
#' @return Called for its side effect (runs the application). Returns
#'   invisibly when the application is closed.
#'
#' @examples
#' if (interactive()) {
#'   run_app()
#' }
#' @export
run_app <- function(launch.browser = TRUE, example = FALSE, modules = beatox_modules(), ...) {
  example <- isTRUE(example)
  modules <- check_modules(modules)
  app <- shiny::shinyApp(
    ui = function(request) app_ui(request, example = example, modules = modules),
    server = function(input, output, session) {
      app_server(input, output, session, example = example, modules = modules)
    }
  )
  shiny::runApp(app, launch.browser = launch.browser, ...)
}
