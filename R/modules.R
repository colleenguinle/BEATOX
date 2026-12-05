# Modules of the application =================================================
# BEATOX is built from independent modules. Each module is described by
# a beatox_module() object: its tab in the sidebar, its user interface,
# its server and (optionally) the function that writes its part of the R
# script of the analysis (R code module). The application (sidebar,
# tabs, servers, R script) is generated from the list of modules given
# by beatox_modules(): adding a module only requires creating its
# beatox_module() object and adding it to this list (or passing it to
# run_app()). See the vignette "Adding a module to BEATOX".
#
# Fixed pages (not modules): Home (first), R code and Bibliography (last).


## Definition of a module --------------------------------------------------

#' Define a module of the BEATOX application
#'
#' Creates the description of a module (one tab of the sidebar) of the
#' application. A module is made of a user interface, a server and,
#' optionally, a function that writes the R code reproducing its results
#' (R code module). Modules are independent: they share information only
#' through the `context` passed to their server.
#'
#' @param id Unique identifier of the module (letters, digits and
#'   underscores, e.g., `"cs"` for a citrate synthase module). It is used as
#'   tab name and as name of the module in the analysis log.
#' @param label Label of the module in the sidebar (e.g.,
#'   `"Citrate synthase activity"`).
#' @param ui Function `function(example)` returning the content of the
#'   tab (Shiny tags). `example` is `TRUE` when the application is opened
#'   with the example dataset.
#' @param server Function `function(input, output, session, context)`
#'   running the server logic of the module (or `NULL` for a page without
#'   server). The value it returns is stored in `context$results[[id]]`,
#'   so that the following modules can use it. `context` is an environment
#'   with:
#'   * `example`: `TRUE` in example mode;
#'   * `log`: the analysis log. Register the parameters of the current
#'     results with `context$log$register(id, function() list(...))`
#'     (return `NULL` while the module has not been calculated) to include
#'     the module in the R script;
#'   * `proteins`: reactive with the protein concentrations calculated in
#'     the Proteins module (`NULL` until they are calculated), used to
#'     normalize activities or concentrations;
#'   * `results`: list of the values returned by the servers of the
#'     modules placed before this one.
#'   For a server written as a Shiny module (with [shiny::moduleServer()]),
#'   create the identifiers of the inputs and outputs of `ui` with
#'   `shiny::NS(id)`.
#' @param rcode Function `function(state, example, states)` returning the
#'   R code of the module as a character string (or `NULL`: the module is
#'   not included in the R script). `state` is the list registered in the
#'   analysis log, `example` is `TRUE` in example mode, and `states` the
#'   list of the states of all the modules. Section titles written as
#'   `"# {N}. Title ----"` are numbered automatically.
#' @param icon Name of a Font Awesome icon for the sidebar (see
#'   [shiny::icon()]).
#' @param description Short description of the module (printed with the
#'   module object).
#'
#' @return An object of class `beatox_module`.
#' @seealso [beatox_modules()], [add_beatox_module()], [run_app()].
#' @examples
#' hello <- beatox_module(
#'   id = "hello",
#'   label = "Hello",
#'   ui = function(example) shiny::tagList(shiny::h1("Hello"), shiny::textOutput("hello_text")),
#'   server = function(input, output, session, context) {
#'     output$hello_text <- shiny::renderText("A new module of BEATOX.")
#'   }
#' )
#' mods <- add_beatox_module(beatox_modules(), hello, after = "looh")
#' if (interactive()) run_app(modules = mods)
#' @export
beatox_module <- function(id, label, ui, server = NULL, rcode = NULL,
                          icon = "vial", description = NULL) {
  if (!is.character(id) || length(id) != 1 || !grepl("^[A-Za-z][A-Za-z0-9_]*$", id)) {
    stop("'id' must be a single name made of letters, digits and underscores.", call. = FALSE)
  }
  if (id %in% BEATOX_FIXED_PAGES) {
    stop("'", id, "' is reserved for a fixed page of the application.", call. = FALSE)
  }
  if (!is.function(ui)) stop("'ui' must be a function(example).", call. = FALSE)
  if (!is.null(server) && !is.function(server)) {
    stop("'server' must be a function(input, output, session, context) or NULL.", call. = FALSE)
  }
  if (!is.null(rcode) && !is.function(rcode)) {
    stop("'rcode' must be a function(state, example, states) or NULL.", call. = FALSE)
  }
  structure(
    list(
      id = id, label = label, ui = ui, server = server, rcode = rcode,
      icon = icon, description = description
    ),
    class = "beatox_module"
  )
}

#' @export
print.beatox_module <- function(x, ...) {
  cat("<BEATOX module> ", x$id, ": ", x$label, "\n", sep = "")
  if (!is.null(x$description)) cat(x$description, "\n")
  invisible(x)
}

# Identifiers of the fixed pages of the application.
BEATOX_FIXED_PAGES <- c("home", "rcode", "bibliography")


## Modules of the package --------------------------------------------------

#' Modules of the BEATOX application
#'
#' Returns the list of the modules of the application, in the order of
#' the sidebar. It can be modified (modules added, removed or reordered)
#' and passed to [run_app()].
#'
#' @return A named list of `beatox_module` objects.
#' @seealso [beatox_module()], [add_beatox_module()].
#' @examples
#' names(beatox_modules())
#' # application without the statistical modules
#' mods <- beatox_modules()[c("proteins", "catalase", "gst", "sod", "ache", "looh")]
#' if (interactive()) run_app(modules = mods)
#' @export
beatox_modules <- function() {
  mods <- list(
    beatox_module(
      "proteins", "Proteins",
      ui = function(example) tab_content(proteins_tab_ui(example)),
      server = function(input, output, session, context) {
        proteins_server(input, output, session, example = context$example, log = context$log)
      },
      rcode = function(state, example, states) rcode_proteins(state, example),
      description = "Protein concentrations (Bradford assay), used to normalize the other modules."
    ),
    beatox_module(
      "catalase", "CAT activity",
      ui = function(example) cat_tab_ui(example),
      server = function(input, output, session, context) {
        cat_module_server("cat", context$proteins, example = context$example, log = context$log)
      },
      rcode = function(state, example, states) rcode_catalase(state, example, !is.null(states$proteins)),
      description = "CAT activity (spectrophotometer cuvettes, one kinetic file per sample)."
    ),
    beatox_module(
      "sod", "SOD activity",
      ui = function(example) tab_content(sod_tab_ui(example)),
      server = function(input, output, session, context) {
        sod_server(input, output, session, context$proteins, example = context$example, log = context$log)
      },
      rcode = function(state, example, states) rcode_sod(state, example, !is.null(states$proteins)),
      description = "Superoxide dismutase activity (microplate kinetics)."
    ),
    beatox_module(
      "gst", "GST activity",
      ui = function(example) tab_content(gst_tab_ui(example)),
      server = function(input, output, session, context) {
        gst_module_server("gst", context$proteins, example = context$example, log = context$log)
      },
      rcode = function(state, example, states) rcode_enzyme(state, example, !is.null(states$proteins)),
      description = "GST activity (microplate kinetics)."
    ),
    beatox_module(
      "ache", "AChE activity",
      ui = function(example) tab_content(ache_tab_ui(example)),
      server = function(input, output, session, context) {
        ache_module_server("ache", context$proteins, example = context$example, log = context$log)
      },
      rcode = function(state, example, states) rcode_enzyme(state, example, !is.null(states$proteins)),
      description = "AChE activity (microplate kinetics)."
    ),
    beatox_module(
      "looh", "LOOH",
      ui = function(example) tab_content(looh_tab_ui(example)),
      server = function(input, output, session, context) {
        looh_server(input, output, session, context$proteins, example = context$example, log = context$log)
      },
      rcode = function(state, example, states) rcode_looh(state, example, !is.null(states$proteins)),
      description = "Lipid hydroperoxides (FOX assay)."
    ),
    beatox_module(
      "univariate", "Univariate tests",
      ui = function(example) tab_content(uni_tab_ui(example)),
      server = function(input, output, session, context) {
        uni_server(input, output, session, example = context$example, log = context$log)
      },
      rcode = function(state, example, states) rcode_univariate(state, example),
      icon = "chart-column",
      description = "Conventional tests: Shapiro-Wilk, Levene, t-test / Wilcoxon, ANOVA / Kruskal-Wallis, Tukey / Dunn."
    ),
    beatox_module(
      "stats", "Statistical models",
      ui = function(example) tab_content(stats_tab_ui(example)),
      server = function(input, output, session, context) {
        stats_server(input, output, session, example = context$example, log = context$log)
      },
      rcode = function(state, example, states) rcode_stats(state, example),
      icon = "chart-column",
      description = "Comparison of groups with generalized linear (mixed) models (GLM / GLMM)."
    ),
    beatox_module(
      "multivariate", "Multivariate analyses",
      ui = function(example) tab_content(multi_tab_ui(example)),
      server = function(input, output, session, context) {
        multi_server(input, output, session, example = context$example, log = context$log)
      },
      rcode = function(state, example, states) rcode_multivariate(state, example),
      icon = "chart-column",
      description = "PCA, correlations, heatmap, PERMANOVA and integrated biomarker response indices (IBR-T, IBR)."
    )
  )
  stats::setNames(mods, vapply(mods, `[[`, "", "id"))
}

#' Add a module to the BEATOX application
#'
#' @param modules List of modules (e.g., `beatox_modules()`).
#' @param module Module created with [beatox_module()].
#' @param after Identifier of the module after which the new module is
#'   placed in the sidebar (`NULL`: at the end, after the Multivariate analyses module).
#'
#' @return The list of modules with the new module.
#' @seealso [beatox_module()] for an example.
#' @export
add_beatox_module <- function(modules, module, after = NULL) {
  if (!inherits(module, "beatox_module")) stop("'module' must be created with beatox_module().", call. = FALSE)
  if (module$id %in% names(modules)) stop("A module with the id '", module$id, "' already exists.", call. = FALSE)
  pos <- if (is.null(after)) length(modules) else match(after, names(modules))
  if (is.na(pos)) stop("Unknown module '", after, "'.", call. = FALSE)
  new <- stats::setNames(list(module), module$id)
  c(modules[seq_len(pos)], new, modules[seq_len(length(modules) - pos) + pos])
}

# Checks a list of modules (run_app(), app_ui(), app_server()).
check_modules <- function(modules) {
  if (length(modules) == 0) stop("At least one module is needed.", call. = FALSE)
  ok <- vapply(modules, inherits, logical(1), what = "beatox_module")
  if (!all(ok)) stop("Every module must be created with beatox_module().", call. = FALSE)
  ids <- vapply(modules, `[[`, "", "id")
  if (anyDuplicated(ids)) stop("Duplicated module ids: ", paste(unique(ids[duplicated(ids)]), collapse = ", "), call. = FALSE)
  stats::setNames(modules, ids)
}

# Sidebar entries: fixed pages and modules, in the order of the sidebar.
menu_table <- function(modules = beatox_modules()) {
  data.frame(
    tab = c("home", names(modules), "rcode", "bibliography"),
    label = c("Home", vapply(modules, `[[`, "", "label"), "R code", "Bibliography"),
    icon = c("house", vapply(modules, `[[`, "", "icon"), "code", "book"),
    stringsAsFactors = FALSE
  )
}
