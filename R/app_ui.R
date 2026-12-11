# UI - Top level (bs4Dash dashboard) =======================================
# Layout: blue top bar, dark blue sidebar with one item per module
# (Home, the modules listed by beatox_modules(), R code,
# Bibliography) and, at the top of the sidebar, a collapsible
# "Links and information" section (GitHub, issues, developer,
# version). The tabs of each module stay inside the module.
# Every asset (Bootstrap, AdminLTE, Font Awesome icons, JavaScript
# libraries) is shipped with the R packages: no internet connection
# is needed to run the application.


# Colors of the dashboard (fresh theme compiled once per R session).
beatox_fresh_theme <- local({
  css <- NULL
  function() {
    if (is.null(css)) {
      css <<- fresh::create_theme(
        fresh::bs4dash_status(
          primary = THEME_PRIMARY, info = THEME_PRIMARY,
          secondary = "#5a6b7d", success = "#2a9d8f", dark = THEME_NAVBAR
        ),
        fresh::bs4dash_sidebar_dark(
          bg = THEME_NAVBAR, hover_bg = "#2a4a73", color = "#d6e0ea",
          hover_color = "#ffffff", active_color = "#ffffff",
          submenu_bg = "#17304f", header_color = "#9fb3c8"
        ),
        fresh::bs4dash_layout(main_bg = THEME_LIGHT, sidebar_width = "280px")
      )
    }
    css
  }
})


# bs4Dash loads two stylesheets from the internet (ionicons, Google
# font). BEATOX uses neither: they are replaced by an empty local file
# with the same dependency name and a higher version (htmltools keeps
# the highest version of a dependency), so that no request leaves the
# computer and the application works offline.
offline_dependencies <- function() {
  dir <- system.file("app", "www", package = "BEATOX")
  lapply(c("ionicons", "googlefonts"), function(nm) {
    htmltools::htmlDependency(
      name = nm, version = "999.0.0", src = c(file = dir),
      stylesheet = "offline-placeholder.css", all_files = FALSE
    )
  })
}


# Example mode can be requested in the address of the page
# ("?example=1"): this is how the "Load example data" button of the
# sidebar reloads the application with the example dataset.
example_requested <- function(request) {
  qs <- if (is.null(request)) "" else request$QUERY_STRING
  if (is.null(qs) || !nzchar(qs)) {
    return(FALSE)
  }
  identical(shiny::parseQueryString(qs)$example, "1")
}


# Content of a module tab built with tabPanel() (used as a bs4Dash tab item).
tab_content <- function(tab) {
  tagList(tab$children)
}


# Button of the example dataset, at the top of the sidebar (outside the
# "Links and information" section, so that it is always visible).
sidebar_example_ui <- function(example = FALSE) {
  div(
    class = "sidebar-example",
    if (example) {
      actionButton("leave_example", "Leave example data",
        icon = icon("arrow-rotate-left"),
        class = "btn-sidebar"
      )
    } else {
      actionButton("load_example", "Load example data",
        icon = icon("folder-open"),
        class = "btn-sidebar"
      )
    }
  )
}


# "Links and information" section at the top of the sidebar.
sidebar_info_ui <- function(example = FALSE) {
  div(
    class = "sidebar-info",
    tags$a(
      class = "sidebar-info-toggle", `data-toggle` = "collapse",
      href = "#sidebar-info-body", role = "button",
      `aria-expanded` = "false", `aria-controls` = "sidebar-info-body",
      icon("circle-info"), " Links and information",
      span(class = "sidebar-info-caret", icon("chevron-down"))
    ),
    div(
      id = "sidebar-info-body", class = "collapse",
      tags$a(href = BEATOX_GITHUB, target = "_blank", icon("github"), " GitHub"),
      tags$a(href = paste0(BEATOX_GITHUB, "/issues"), target = "_blank", icon("bug"), " Report a problem"),
      span(HTML("&copy; "), BEATOX_AUTHOR, span(" (", .noWS = "after"), tags$a(href = BEATOX_ORCID, target = "_blank", class = "orcid-link", "ORCID", .noWS = "outside"), span(")", .noWS = "before")),
      span(BEATOX_YEAR, " - Version ", BEATOX_VERSION)
    )
  )
}


# Home page.
home_tab_ui <- function(example = FALSE) {
  tagList(
    h1("Welcome to BEATOX"),
    p(
      strong("BEATOX"), " (Biochemical Endpoint Analysis toolkit for ecoTOXicology) is an ",
      "R/Shiny application designed to simplify and automate the analysis of data ",
      "from biochemical assays commonly used in ecotoxicology (e.g., quantification ",
      "of proteins and lipid hydroperoxides, activities of catalase, superoxide ",
      "dismutase, glutathione S-transferase and acetylcholinesterase). Its aim is ",
      "to make these analyses faster, more traceable and reproducible."
    ),
    p(
      "Each module can be used independently of the others. For example, the 'Univariate tests' ",
      "module can be used on its own. What matters is that the data table ",
      "follows the expected format when it is imported. "
    ),
    p(
      "Although developed for ecotoxicology, BEATOX can be used in any field where ",
      "these assays are measured, such as ecophysiology or stress ecology, and its ",
      "statistical modules accept any data table."
    ),
    if (example) {
      example_intro_ui()
    } else {
      tagList(
        h3("Example dataset"),
        p(
          "To try out the application, click ", strong("Load example data"),
          " at the top of the sidebar. A simulated dataset is then loaded in every module."
        )
      )
    },
    h3("Data formats"),
    p(
      "Every import accepts .csv, .txt, .xlsx and .xls files. Files exported from the ",
      "Varioskan LUX plate reader are read directly. For files from other ",
      "plate readers, arrange the data in one of the generic formats below:"
    ),
    tags$ul(
      tags$li(
        strong("Kinetic readings "), "(SOD, GST and AChE activities): a time column whose ",
        "header starts with 'Time' (values in seconds, or in minutes when the header ",
        span("says 'min', or h:mm:ss) and one column per well, named after the well (", .noWS = "after"),
        code("A01", .noWS = "outside"), " or ", code("A1", .noWS = "outside"), span("). ", .noWS = "before"),
        downloadLink("download_template_kinetic", "Download the template")
      ),
      tags$li(
        strong("End-point readings "), "(Proteins and LOOH): a plate matrix, with the column ",
        "numbers 1 to 12 in the first row and the row letters A to H in the first column. ",
        downloadLink("download_template_endpoint", "Download the template")
      ),
      tags$li(
        strong("Spectrophotometer kinetics "), "(CAT activity): a time column ('Time/s') ",
        "and one absorbance column per cuvette, named after the measurement (unique names; ",
        "'Blank 1', 'Blank 2' for the cuvettes without extract; the volume of extract can be ",
        "written in the name, e.g., 'Sample-3 10UL'). ",
        downloadLink("download_template_cuvette", "Download the template")
      )
    ),
    p(
      strong("Plate layout already in the data files. "),
      "In the plate modules, the plate layout (tab 01) can be skipped when the ",
      "data file contains it: sheet 'Layout definitions' of the Varioskan exports, ",
      "or, for other plate readers, a sheet whose name contains ", code("Layout", .noWS = "outside"),
      span(", containing the well names laid out as a 96-well plate.", .noWS = "before")
    ),
    check_details("Units of the results of each module", units_table_ui()),
    h3("Good practice"),
    p(
      "Decide on the parameters of the analysis (R\u00b2 thresholds of linear regressions, ",
      "calculation parameters) and the criteria for removing a measurement before looking ",
      "at the results, and apply them in the same way to all the samples. Every choice is ",
      "recorded in the Excel exports and in the R script of the analysis ('R code' module).",
    ),
    h3("Vocabulary"),
    tags$ul(
      tags$li(strong("Biological replicates: "), "biological samples (e.g., individuals, pools of individuals, cell cultures)."),
      tags$li(
        strong("Technical replicates: "),
        "replicate wells of the same sample on a microplate (replicate measurements ",
        "for the CAT activity module)."
      ),
      tags$li(
        strong("Variables: "),
        "every numeric column of the dataset analyzed in the modules 'Univariate tests', ",
        "'Statistical models' and 'Multivariate analyses' (biomarkers, physico-chemical ",
        "parameters, morphometry...), except Sample, Group and Tank."
      )
    ),
    hr(),
    p(
      class = "home-credits",
      HTML(paste0(
        "Developed by ", BEATOX_AUTHOR, " (<a href=\"", BEATOX_ORCID, "\" target=\"_blank\">ORCID</a>), ",
        BEATOX_AFFILIATION, "."
      ))
    )
  )
}


#' Application user interface
#'
#' @param request Internal parameter of Shiny (bookmarking).
#' @param example Logical: example mode (see beatox_example()).
#' @param modules List of modules (see beatox_modules()).
#' @noRd
app_ui <- function(request, example = FALSE, modules = beatox_modules()) {
  example <- isTRUE(example) || example_requested(request)
  modules <- check_modules(modules)
  menu <- menu_table(modules)

  menu_items <- lapply(seq_len(nrow(menu)), function(i) {
    bs4Dash::menuItem(menu$label[i], tabName = menu$tab[i], icon = icon(menu$icon[i]))
  })

  # one tab per page: Home, the modules, R code and Bibliography
  tab_items <- c(
    list(bs4Dash::tabItem("home", home_tab_ui(example))),
    lapply(modules, function(m) bs4Dash::tabItem(m$id, m$ui(example))),
    list(
      bs4Dash::tabItem("rcode", rcode_tab_ui()),
      bs4Dash::tabItem("bibliography", bibliography_tab_ui())
    )
  )

  bs4Dash::dashboardPage(
    title = "BEATOX",
    freshTheme = beatox_fresh_theme(),
    dark = NULL,
    help = NULL,
    fullscreen = FALSE,
    scrollToTop = TRUE,
    header = bs4Dash::dashboardHeader(
      title = bs4Dash::dashboardBrand(title = "BEATOX", color = "primary"),
      skin = "dark",
      status = "primary",
      border = FALSE,
      controlbarIcon = NULL
    ),
    sidebar = bs4Dash::dashboardSidebar(
      skin = "dark",
      status = "primary",
      elevation = 3,
      minified = FALSE,
      expandOnHover = FALSE,
      id = "sidebar",
      sidebar_example_ui(example),
      sidebar_info_ui(example),
      do.call(bs4Dash::sidebarMenu, c(list(id = "main_tabs"), menu_items))
    ),
    body = bs4Dash::dashboardBody(
      offline_dependencies(),
      tags$head(
        tags$style(HTML(shared_css)),
        tags$script(HTML(collapsible_boxes_js)),
        # English page: decimal point (not comma) in the numeric inputs,
        # whatever the language of the web browser
        tags$script(HTML("document.documentElement.setAttribute('lang', 'en');"))
      ),
      div(
        id = "stats-loading-popup",
        class = "loading-popup",
        div(class = "loading-spinner"),
        div(
          strong(class = "loading-message", "Calculating the results of all variables..."), br(),
          tags$small("This can take a while. Please wait until the results appear.")
        )
      ),
      if (example) example_banner_ui(),
      do.call(bs4Dash::tabItems, unname(tab_items))
    )
  )
}
