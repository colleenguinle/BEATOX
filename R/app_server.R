# Server - top level =======================================================
# The servers of the modules (see modules.R) are started in the order of
# the sidebar. The modules are independent; they share a context:
#   - the reactive with the mean protein concentrations of the
#     Proteins module, which the other assay modules can use for
#     normalization (specific activity, LOOH concentration);
#   - the values returned by the servers of the previous modules (e.g.,
#     the results of the Statistical models module, used by the IBR-T
#     module);
#   - the analysis log, filled by every module and turned into an R
#     script by the R code module.

# TRUE when the page was opened with "?example=1" in its address.
example_from_url <- function(session) {
  qs <- tryCatch(isolate(session$clientData$url_search), error = function(e) NULL)
  if (is.null(qs) || !nzchar(qs)) {
    return(FALSE)
  }
  identical(shiny::parseQueryString(qs)$example, "1")
}


#' Application server logic
#'
#' @param input,output,session Internal parameters of Shiny.
#' @param example Logical: example mode (see beatox_example()).
#' @param modules List of modules (see beatox_modules()).
#' @noRd
app_server <- function(input, output, session, example = FALSE, modules = beatox_modules()) {
  example <- isTRUE(example) || example_from_url(session)
  modules <- check_modules(modules)

  # Information shared by the modules (see beatox_module())
  context <- new.env(parent = emptyenv())
  context$example <- example
  context$log <- analysis_log_new()
  context$results <- list()
  context$proteins <- reactive({
    p <- context$results$proteins
    if (is.null(p)) NULL else p()
  })

  for (m in modules) {
    if (is.null(m$server)) next
    value <- m$server(input, output, session, context)
    if (!is.null(value)) context$results[[m$id]] <- value
  }

  rcode_server(input, output, session, context$log, example = example, modules = modules)

  # Downloads: answered once the server is free, i.e. once the file being
  # downloaded is ready (closes the waiting window, see app_assets.R)
  observeEvent(input$beatox_download_ping, {
    session$sendCustomMessage("beatox_download_done", TRUE)
  })

  # Templates of the generic import formats (Home page)
  output$download_template_kinetic <- downloadHandler(
    filename = "BEATOX_template_kinetic.xlsx",
    content = function(file) file.copy(beatox_template_file("Template_kinetic_generic.xlsx"), file)
  )
  output$download_template_cuvette <- downloadHandler(
    filename = "BEATOX_template_kinetic_cuvette.xlsx",
    content = function(file) file.copy(beatox_template_file("Template_kinetic_cuvette.xlsx"), file)
  )
  output$download_template_endpoint <- downloadHandler(
    filename = "BEATOX_template_endpoint_plate.xlsx",
    content = function(file) file.copy(beatox_template_file("Template_endpoint_plate.xlsx"), file)
  )

  # ---- Example dataset: loaded by reloading the page in example mode

  observeEvent(input$load_example, {
    shinyWidgets::ask_confirmation(
      inputId = "load_example_confirm",
      title = "Load example data?",
      text = paste0(
        "A simulated dataset will be loaded in every module. Any data already ",
        "entered or imported in this session will be lost."
      ),
      type = "warning",
      btn_labels = c("Cancel", "Load example data"),
      btn_colors = c("#a9b2bc", THEME_PRIMARY)
    )
  })

  observeEvent(input$load_example_confirm, {
    if (isTRUE(input$load_example_confirm)) {
      session$sendCustomMessage("beatox-navigate", "?example=1")
    }
  })

  observeEvent(input$leave_example, {
    shinyWidgets::ask_confirmation(
      inputId = "leave_example_confirm",
      title = "Leave the example dataset?",
      text = "The application will restart empty, ready for your own data.",
      type = "question",
      btn_labels = c("Cancel", "Leave example data"),
      btn_colors = c("#a9b2bc", THEME_PRIMARY)
    )
  })

  observeEvent(input$leave_example_confirm, {
    if (isTRUE(input$leave_example_confirm)) {
      session$sendCustomMessage("beatox-navigate", "")
    }
  })
}
