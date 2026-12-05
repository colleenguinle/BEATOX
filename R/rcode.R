# R code module: R script of the analysis (traceability) ===================
# Every module registers in the analysis log a function that returns
# the settings actually used for its current results (files, plate
# layouts, sample table, parameters, wells or values removed). The R
# code module turns these settings into an R script that calls the
# analysis functions of the package (pipelines.R): running the script
# gives the same results as the application.


## Analysis log ------------------------------------------------------------

analysis_log_new <- function() {
  env <- new.env(parent = emptyenv())
  env$getters <- list()
  list(
    register = function(name, fun) env$getters[[name]] <- fun,
    state = function(name) {
      f <- env$getters[[name]]
      if (is.null(f)) return(NULL)
      tryCatch(isolate(f()), error = function(e) NULL)
    },
    names = function() names(env$getters),
    getter = function(name) env$getters[[name]]
  )
}

log_register <- function(log, name, fun) {
  if (!is.null(log)) log$register(name, fun)
  invisible(NULL)
}

# Wells removed by the user, from an undo history (the first element of
# the history is the table before the first removal).
removed_from_history <- function(history, current) {
  if (length(history) == 0 || is.null(current)) return(character(0))
  setdiff(history[[1]]$Well, current$Well)
}

# Protein source of a module, for the script: "tab" (Proteins module of
# the session), a protein file name, or NULL when not calculated.
protein_source_state <- function(input, prefix, calculated) {
  if (!isTRUE(calculated)) return(NULL)
  src <- input[[paste0(prefix, "protein_source")]]
  if (identical(src, "tab")) return(list(type = "tab"))
  f <- input[[paste0(prefix, "protein_file")]]
  if (is.null(f)) return(NULL)
  list(type = "file", file = f$name)
}


## Code generation ---------------------------------------------------------

rc_str <- function(x) {
  x <- as.character(x)
  if (length(x) == 0) return("character(0)")
  v <- encodeString(x, quote = "\"")
  if (length(v) == 1) v else paste0("c(", paste(v, collapse = ", "), ")")
}

rc_num <- function(x) {
  if (is.null(x) || length(x) == 0 || all(is.na(x))) return("NA")
  out <- format(x, digits = 15, trim = TRUE)
  if (length(out) == 1) out else paste0("c(", paste(out, collapse = ", "), ")")
}

rc_lgl <- function(x) if (isTRUE(x)) "TRUE" else "FALSE"

rc_file <- function(name, example) {
  if (isTRUE(example)) paste0("beatox_example_file(", rc_str(name), ")") else paste0("file.path(data_dir, ", rc_str(name), ")")
}

rc_files <- function(names, example) {
  paste0("c(\n    ", paste(vapply(names, rc_file, "", example = example), collapse = ",\n    "), "\n  )")
}

rc_layouts <- function(plates) {
  paste0("list(\n  ", paste(vapply(plates, plate_to_code, "", indent = "  "), collapse = ",\n  "), "\n)")
}

rc_sample_table <- function(df) {
  cols <- c(
    paste0("  SampleID = ", rc_str(df$SampleID)),
    paste0("  Dilution_factor = ", rc_str(df$Dilution_factor))
  )
  if ("Sample_volume_uL" %in% names(df)) cols <- c(cols, paste0("  Sample_volume_uL = ", rc_num(to_numeric(df$Sample_volume_uL))))
  paste0("data.frame(\n", paste(cols, collapse = ",\n"), ",\n  stringsAsFactors = FALSE\n)")
}

# Section titles of the script, recognized by the navigation pane of
# RStudio ("Outline", Ctrl/Cmd + Shift + O): a comment line ending with
# "----" is a section, "##" a sub-section. "{N}" is replaced by the
# number of the section in rcode_generate().
rc_title_line <- function(prefix, title) {
  line <- paste0(prefix, " ", title, " ")
  paste0(line, strrep("-", max(4, 76 - nchar(line))))
}

rc_section <- function(title) {
  paste0("\n\n", rc_title_line("#", paste0("{N}. ", title)), "\n")
}

rc_sub <- function(k, title) {
  paste0("\n", rc_title_line("##", paste0("{N}.", k, " ", title)), "\n")
}

rc_proteins_arg <- function(src, example, have_proteins) {
  if (is.null(src)) return(NULL)
  if (identical(src$type, "tab")) {
    if (have_proteins) return("  proteins = prot")
    return("  proteins = NULL  # Proteins module not calculated in the session")
  }
  paste0("  proteins = ", rc_file(src$file, example))
}

rc_call <- function(fun, args) {
  args <- args[!vapply(args, is.null, logical(1))]
  args <- vapply(args, rc_flag_default, "", fun = fun)
  # the comment flagging a changed parameter goes after the comma
  out <- character(0)
  for (i in seq_along(args)) {
    a <- args[[i]]
    sep <- if (i < length(args)) "," else ""
    m <- regmatches(a, regexec("^(.*?)(  # .*)$", a))[[1]]
    out <- c(out, if (length(m) == 3) paste0(m[2], sep, m[3]) else paste0(a, sep))
  }
  paste0(fun, "(\n", paste(out, collapse = "\n"), "\n)")
}

# Adds "  # default: x" to an argument of the script whose value differs
# from the default value of the function (literal values only: numbers,
# logical values, character strings).
rc_flag_default <- function(arg, fun) {
  m <- regmatches(arg, regexec("^\\s*([A-Za-z_][A-Za-z0-9_.]*) = (.*)$", arg))[[1]]
  if (length(m) != 3 || grepl("#", m[3], fixed = TRUE)) return(arg)
  f <- tryCatch(get(fun, envir = asNamespace("BEATOX")), error = function(e) NULL)
  if (is.null(f) || !m[2] %in% names(formals(f))) return(arg)
  expr <- tryCatch(parse(text = m[3])[[1]], error = function(e) NULL)
  if (is.null(expr) || !all(all.names(expr) %in% c("c", "-"))) return(arg)
  value <- tryCatch(eval(expr, baseenv()), error = function(e) NULL)
  default <- tryCatch(eval(formals(f)[[m[2]]], asNamespace("BEATOX")), error = function(e) NULL)
  if (is.null(value) || is.null(default) || !is.atomic(default) || length(default) == 0) return(arg)
  if (isTRUE(all.equal(value, default, check.attributes = FALSE))) return(arg)
  if (length(default) > 1 && is.character(default)) return(arg)  # choices of match.arg()
  paste0(arg, "  # changed (default: ", rc_value_text(default), ")")
}

rc_value_text <- function(x) {
  if (is.character(x)) return(rc_str(x))
  if (is.logical(x)) return(paste(ifelse(x, "TRUE", "FALSE"), collapse = ", "))
  rc_num(x)
}

rcode_proteins <- function(s, example) {
  paste0(
    rc_section("Proteins (Bradford, 1976)"),
    rc_sub(1, "Plate layouts (blanks, standards and samples)"),
    "prot_layouts <- ", rc_layouts(s$layouts), "\n\n",
    rc_sub(2, "Sample table (dilution factors)"),
    "prot_sample_table <- ", rc_sample_table(s$sample_table), "\n",
    rc_sub(3, "Calculation (calibration curve(s) and protein concentrations)"),
    "prot <- ", rc_call("beatox_proteins", c(
      paste0("  files = ", rc_files(s$files$plates, example)),
      "  layouts = prot_layouts",
      "  sample_table = prot_sample_table",
      if (!is.null(s$curve_for)) {
        paste0("  curve_for = ", rc_num(s$curve_for), "  # plate of the calibration curve used by each plate")
      },
      paste0("  include_blank = ", rc_lgl(s$include_blank)),
      paste0("  removed_calibration_wells = ", rc_str(s$removed_calibration_wells)),
      paste0("  removed_wells = ", rc_str(s$removed_wells)),
      paste0("  include_outside = ", rc_lgl(s$include_outside))
    )), "\n",
    rc_sub(4, "Results"),
    "prot$calibration_parameters\n",
    "head(prot$means)\n"
  )
}

rc_measurement_table <- function(df) {
  paste0(
    "data.frame(\n",
    "  Measurement = ", rc_str(df$Measurement), ",\n",
    "  SampleID = ", rc_str(df$SampleID), ",\n",
    "  Sample_volume_uL = ", rc_num(to_numeric(df$Sample_volume_uL)), ",\n",
    "  Dilution_factor = ", rc_str(df$Dilution_factor), ",\n",
    "  stringsAsFactors = FALSE\n)"
  )
}

rcode_catalase <- function(s, example, have_proteins) {
  paste0(
    rc_section("Catalase activity (Claiborne, 1985)"),
    rc_sub(1, "Measurement table (SampleIDs, volumes of extract, dilution factors)"),
    "cat_measurements <- ", rc_measurement_table(s$measurement_table), "\n",
    rc_sub(2, "Calculation (kinetic regressions, activities and specific activities)"),
    "catalase <- ", rc_call("beatox_catalase", c(
      if (identical(s$type, "combined")) {
        c(
          paste0("  combined_file = ", rc_file(s$files, example)),
          if (!is.null(s$sheet)) paste0("  sheet = ", rc_str(s$sheet))
        )
      } else {
        paste0("  files = ", rc_files(s$files, example))
      },
      "  measurement_table = cat_measurements",
      paste0("  total_volume = ", rc_num(s$total_volume)),
      paste0("  window_start = ", rc_num(s$window_start)),
      paste0("  window_end = ", rc_num(s$window_end)),
      paste0("  automatic = ", rc_lgl(s$automatic)),
      paste0("  min_points = ", rc_num(s$min_points)),
      paste0("  r2_threshold = ", rc_num(s$r2_threshold)),
      paste0("  removed_measurements = ", rc_str(s$removed_measurements)),
      paste0("  epsilon = ", rc_num(s$epsilon)),
      paste0("  optical_path = ", rc_num(s$optical_path)),
      paste0("  removed_replicates = ", rc_str(s$removed_replicates)),
      rc_proteins_arg(s$proteins, example, have_proteins)
    )), "\n",
    rc_sub(3, "Results"),
    "head(catalase$means)\n",
    if (!is.null(s$proteins)) "head(catalase$specific)\n" else ""
  )
}

rcode_enzyme <- function(s, example, have_proteins) {
  obj <- tolower(s$assay)
  paste0(
    rc_section(paste0(s$assay, " activity (", s$reference, ")")),
    rc_sub(1, "Plate layouts"),
    obj, "_layouts <- ", rc_layouts(s$layouts), "\n\n",
    rc_sub(2, "Sample table (dilution factors and sample volumes)"),
    obj, "_sample_table <- ", rc_sample_table(s$sample_table), "\n",
    rc_sub(3, "Calculation (kinetic regressions, activities and specific activities)"),
    obj, " <- ", rc_call(paste0("beatox_", obj), c(
      paste0("  files = ", rc_files(s$files, example)),
      paste0("  layouts = ", obj, "_layouts"),
      paste0("  sample_table = ", obj, "_sample_table"),
      paste0("  r2_threshold = ", rc_num(s$r2_threshold)),
      paste0("  min_points = ", rc_num(s$min_points)),
      paste0("  window_start = ", rc_num(s$window_start)),
      paste0("  window_end = ", rc_num(s$window_end)),
      paste0("  automatic = ", rc_lgl(s$automatic)),
      paste0("  removed_regression_wells = ", rc_str(s$removed_regression_wells)),
      paste0("  epsilon = ", rc_num(s$epsilon)),
      paste0("  total_volume = ", rc_num(s$total_volume)),
      paste0("  optical_path = ", rc_num(s$optical_path)),
      paste0("  removed_wells = ", rc_str(s$removed_wells)),
      rc_proteins_arg(s$proteins, example, have_proteins)
    )), "\n",
    rc_sub(4, "Results"),
    "head(", obj, "$means)\n",
    if (!is.null(s$proteins)) paste0("head(", obj, "$specific)\n") else ""
  )
}

rcode_sod <- function(s, example, have_proteins) {
  paste0(
    rc_section("SOD activity (Paoletti et al., 1986; Noury, 2016)"),
    rc_sub(1, "Plate layouts (blanks, standards and samples)"),
    "sod_layouts <- ", rc_layouts(s$layouts), "\n\n",
    rc_sub(2, "Sample table (dilution factors and sample volumes)"),
    "sod_sample_table <- ", rc_sample_table(s$sample_table), "\n",
    rc_sub(3, "Calculation (calibration curve(s), activities and specific activities)"),
    "sod <- ", rc_call("beatox_sod", c(
      paste0("  files = ", rc_files(s$files$plates, example)),
      "  layouts = sod_layouts",
      "  sample_table = sod_sample_table",
      if (!is.null(s$curve_for)) {
        paste0("  curve_for = ", rc_num(s$curve_for), "  # plate of the calibration curve used by each plate")
      },
      paste0("  window_start = ", rc_num(s$window_start)),
      paste0("  window_end = ", rc_num(s$window_end)),
      paste0("  removed_calibration_wells = ", rc_str(s$removed_calibration_wells)),
      paste0("  inhibition_min = ", rc_num(s$inhibition_min)),
      paste0("  inhibition_max = ", rc_num(s$inhibition_max)),
      paste0("  removed_regression_wells = ", rc_str(s$removed_regression_wells)),
      paste0("  standard_volume = ", rc_num(s$standard_volume)),
      paste0("  removed_wells = ", rc_str(s$removed_wells)),
      paste0("  include_outside = ", rc_lgl(s$include_outside)),
      rc_proteins_arg(s$proteins, example, have_proteins)
    )), "\n",
    rc_sub(4, "Results"),
    "sod$calibration_parameters\n",
    "head(sod$means)\n",
    if (!is.null(s$proteins)) "head(sod$specific)\n" else ""
  )
}

rcode_looh <- function(s, example, have_proteins) {
  paste0(
    rc_section("LOOH (FOX assay, Arab and Steghens, 2004)"),
    rc_sub(1, "Plate layouts (blanks, standards and samples)"),
    "looh_layouts <- ", rc_layouts(s$layouts), "\n\n",
    rc_sub(2, "Sample table (dilution factors and sample volumes)"),
    "looh_sample_table <- ", rc_sample_table(s$sample_table), "\n",
    rc_sub(3, "Calculation (calibration curve(s), TBH equivalents and LOOH per mg of proteins)"),
    "looh <- ", rc_call("beatox_looh", c(
      paste0("  files_before = ", rc_files(s$files$before, example)),
      paste0("  files_after = ", rc_files(s$files$after, example)),
      "  layouts = looh_layouts",
      "  sample_table = looh_sample_table",
      if (!is.null(s$curve_for)) {
        paste0("  curve_for = ", rc_num(s$curve_for), "  # plate of the calibration curve used by each plate")
      },
      paste0("  standard_volume = ", rc_num(s$standard_volume)),
      paste0("  include_blank = ", rc_lgl(s$include_blank)),
      paste0("  removed_calibration_wells = ", rc_str(s$removed_calibration_wells)),
      paste0("  removed_wells = ", rc_str(s$removed_wells)),
      paste0("  include_outside = ", rc_lgl(s$include_outside)),
      rc_proteins_arg(s$proteins, example, have_proteins)
    )), "\n",
    rc_sub(4, "Results"),
    "looh$calibration_parameters\n",
    "head(looh$means)\n",
    if (!is.null(s$proteins)) "head(looh$final)\n" else ""
  )
}

rcode_stats <- function(s, example) {
  fam <- s$families
  fam_code <- paste0("c(", paste0(encodeString(names(fam), quote = "`"), " = ", encodeString(unname(fam), quote = "\""), collapse = ", "), ")")
  fam_code <- gsub("`", "\"", fam_code)
  deviations <- names(fam)[fam != STATS_DEFAULT_FAMILY]
  just <- if (length(deviations) > 0) {
    paste0(
      "# Distributions other than the default (Gamma) and their justification:\n",
      paste0("#   ", deviations, ": ", s$justifications[deviations], collapse = "\n"), "\n"
    )
  } else {
    ""
  }
  excl <- s$exclusions
  excl_code <- if (is.null(excl) || nrow(excl) == 0) {
    "NULL"
  } else {
    paste0(
      "data.frame(\n",
      "  Row_ID = ", rc_num(excl$Row_ID), ",\n",
      "  Sample = ", rc_str(excl$Sample), ",\n",
      "  Variable = ", rc_str(excl$Variable), ",\n",
      "  Reason = ", rc_str(excl$Reason), ",\n",
      "  stringsAsFactors = FALSE\n)"
    )
  }
  paste0(
    rc_section("Statistical models"),
    rc_sub(1, "Values removed (with their biological or technical reason)"),
    "stats_exclusions <- ", excl_code, "\n",
    rc_sub(2, "Analysis of every variable (GLM / GLMM)"),
    just,
    "stats <- ", rc_call("beatox_stats", c(
      paste0("  data_file = ", rc_file(s$file, example)),
      paste0("  reference = ", rc_str(s$reference)),
      paste0("  families = ", fam_code),
      paste0("  comparisons = ", rc_str(s$comparisons)),
      paste0("  alpha = ", rc_num(s$alpha)),
      paste0("  robustness = ", rc_lgl(s$robustness)),
      paste0("  ignore_tank = ", rc_lgl(s$ignore_tank)),
      paste0("  variance_model = ", rc_str(s$variance_model)),
      "  exclusions = stats_exclusions",
      paste0("  fdr = ", rc_lgl(s$fdr))
    )), "\n",
    rc_sub(3, "Results"),
    "stats$summary\n"
  )
}

rcode_univariate <- function(s, example) {
  excl <- s$exclusions
  excl_code <- if (is.null(excl) || nrow(excl) == 0) {
    NULL
  } else {
    paste0(
      "# Values removed (with their biological or technical reason)\n",
      "uni_exclusions <- data.frame(\n",
      "  Row_ID = ", rc_num(excl$Row_ID), ",\n",
      "  Sample = ", rc_str(excl$Sample), ",\n",
      "  Variable = ", rc_str(excl$Variable), ",\n",
      "  Reason = ", rc_str(excl$Reason), ",\n",
      "  stringsAsFactors = FALSE\n)\n"
    )
  }
  paste0(
    rc_section("Univariate tests"),
    rc_sub(1, "Tests of every variable"),
    excl_code,
    "uni <- ", rc_call("beatox_univariate", c(
      paste0("  data_file = ", rc_file(s$file, example)),
      paste0("  alpha = ", rc_num(s$alpha)),
      paste0("  comparisons = ", rc_str(s$comparisons)),
      if (!is.null(s$reference)) paste0("  reference = ", rc_str(s$reference)),
      paste0("  p_adjust = ", rc_str(s$p_adjust)),
      paste0("  test = ", rc_str(s$test)),
      paste0("  protected = ", rc_lgl(s$protected)),
      if (!is.null(s$letter_order)) paste0("  letter_order = ", rc_str(s$letter_order)),
      if (!is.null(excl_code)) "  exclusions = uni_exclusions"
    )), "\n",
    rc_sub(2, "Results"),
    "uni$summary\n",
    "uni$pairwise\n"
  )
}

rcode_multivariate <- function(s, example) {
  paste0(
    rc_section("Multivariate analyses"),
    rc_sub(1, "PCA, correlations, heatmap, PERMANOVA and integrated index"),
    "multi <- ", rc_call("beatox_multivariate", c(
      paste0("  data_file = ", rc_file(s$file, example)),
      paste0("  variables = c(", paste(vapply(s$variables, rc_str, character(1)), collapse = ", "), ")"),
      paste0("  positive_only = ", rc_lgl(s$positive_only)),
      paste0("  missing = ", rc_str(if (is.null(s$missing)) "median" else s$missing)),
      if (isTRUE(s$log)) "  log = TRUE",
      if (!is.null(s$reference)) paste0("  reference = ", rc_str(s$reference)),
      if (!is.null(s$reference)) paste0("  source = ", rc_str(if (is.null(s$source)) "univariate" else s$source)),
      paste0("  alpha = ", rc_num(if (is.null(s$alpha) || is.na(s$alpha)) 0.05 else s$alpha)),
      paste0("  permutations = ", rc_num(if (is.null(s$permutations) || is.na(s$permutations)) 999 else s$permutations)),
      if (length(s$inhibited) > 0) paste0("  inhibited = c(", paste(vapply(s$inhibited, rc_str, character(1)), collapse = ", "), ")")
    )), "\n",
    rc_sub(2, "Results"),
    "multi$pca$eigen\n",
    "multi$permanova$global\n",
    if (is.null(s$reference)) "multi$index$ibr\n" else "multi$index$ibrt\n"
  )
}

rcode_ibrt <- function(s) {
  paste0(
    rc_section("IBR-T index (Catteau et al., 2023)"),
    rc_sub(1, "Calculation"),
    "# Responses selected for each condition: adjusted p-value of the comparison\n",
    "# with the reference condition lower than alpha (Statistical models).\n",
    "ibrt <- beatox_ibrt(stats)\n",
    rc_sub(2, "Results"),
    "ibrt$ibrt\n"
  )
}


#' R script of an analysis
#'
#' @param states Named list of module parameters (from the analysis log).
#' @param example Logical: the files are the example files of the package.
#' @param modules List of modules (see beatox_modules()): order of the
#'   sections and function writing the code of each module.
#' @return The R script as a single character string.
#' @noRd
rcode_generate <- function(states, example = FALSE, modules = beatox_modules()) {
  modules <- check_modules(modules)
  states <- states[!vapply(states, is.null, logical(1))]
  header <- paste0(
    rc_title_line("#", "0. About this script"), "\n",
    "# R code of the analysis done with BEATOX (Biochemical Endpoint Analysis\n",
    "# toolkit for ecoTOXicology), generated by ", APP_VERSION, " on ",
    format(Sys.time(), "%Y-%m-%d %H:%M"), ".\n",
    "# Running this script reproduces the calculations done in the\n",
    "# application, with the same parameters (plate layouts, sample tables,\n",
    "# parameters, wells and values removed).\n",
    "# Parameters that differ from the default values of the functions are\n",
    "# flagged with the comment '# changed (default: ...)'.\n",
    "# In RStudio, open the outline of the sections with the 'Outline' button\n",
    "# of the script pane (or Ctrl/Cmd + Shift + O) to navigate in the script.\n",
    "#\n",
    "# Modules included: ",
    if (length(states) == 0) "none" else paste(vapply(modules[intersect(names(modules), names(states))], `[[`, "", "label"), collapse = ", "), "\n",
    "# Software: R ", R.version$major, ".", R.version$minor,
    ", BEATOX ", BEATOX_VERSION, ", glmmTMB ", as.character(utils::packageVersion("glmmTMB")), "\n",
    "\n\n", rc_title_line("#", "1. Setup: package and data files"), "\n",
    "library(BEATOX)\n\n",
    if (isTRUE(example)) {
      "# Example dataset of the package: the files are read with beatox_example_file().\n"
    } else {
      paste0(
        "# Folder that contains the data files imported in the application\n",
        "# (plate reader exports, protein files, data table):\n",
        "data_dir <- \"path/to/your/data\"\n"
      )
    }
  )
  if (length(states) == 0) {
    return(paste0(header, "\n# No module has been calculated yet in this session.\n"))
  }
  body <- unlist(lapply(modules, function(m) {
    st <- states[[m$id]]
    if (is.null(st) || is.null(m$rcode)) return(NULL)
    m$rcode(st, example, states)
  }))
  # sections numbered from 2 (0 = about, 1 = setup)
  body <- vapply(seq_along(body), function(i) gsub("{N}", i + 1, body[[i]], fixed = TRUE), character(1))
  paste0(header, paste(body, collapse = ""))
}


## UI and server of the R code module --------------------------------------

rcode_tab_ui <- function() {
  tagList(
    h1("R code of the analysis"),
    p(
      "This module writes the R script that reproduces the analyses done in ",
      "this session: the plate layouts, the sample tables, the parameters and ",
      "the wells or values removed are written in the script, which calls the ",
      "analysis functions of the BEATOX package. Keep it with your data and ",
      "results: it documents every step of the calculation (traceability) and ",
      "can be run again in R or provided as supplementary material."
    ),
    div(
      class = "formula-box",
      h3("How to use the script"),
      tags$ol(
        tags$li("Complete the modules of your analysis in the application."),
        tags$li("Click on 'Generate R code' (the script is updated with the current results of every module)."),
        tags$li(
          "Download the script, put it with your data files and set ", code("data_dir"),
          " at the top of the script to the folder that contains them."
        ),
        tags$li("Run it in R or RStudio: the tables of results are those of the application.")
      ),
      p(
        "Only the modules whose calculations have been completed are included. ",
        "A module is included with its latest results: if you change a parameter, ",
        "recalculate the module, then generate the code again."
      )
    ),
    actionButton("rcode_generate", "Generate R code", icon = icon("code"), class = "btn-primary"),
    downloadButton("rcode_download", "Download R script (.R)"),
    br(), br(),
    uiOutput("rcode_modules"),
    verbatimTextOutput("rcode_text")
  )
}


rcode_server <- function(input, output, session, log, example = FALSE, modules = beatox_modules()) {
  modules <- check_modules(modules)

  script <- reactiveVal(NULL)

  collect <- function() {
    stats::setNames(lapply(log$names(), log$state), log$names())
  }

  observeEvent(input$rcode_generate, {
    script(rcode_generate(collect(), example = example, modules = modules))
  })

  output$rcode_modules <- renderUI({
    req(script())
    states <- collect()
    done <- intersect(names(modules), names(states)[!vapply(states, is.null, logical(1))])
    labels <- vapply(modules[done], `[[`, "", "label")
    if (length(done) == 0) {
      return(p(class = "warning-text", "No module has been calculated yet: complete a module first."))
    }
    p(class = "success-text", paste0("Modules included in the script: ", paste(labels, collapse = ", "), "."))
  })

  output$rcode_text <- renderText({
    req(script())
    script()
  })

  output$rcode_download <- downloadHandler(
    filename = function() paste0("BEATOX_analysis_", Sys.Date(), ".R"),
    content = function(file) {
      txt <- script()
      if (is.null(txt)) txt <- rcode_generate(collect(), example = example, modules = modules)
      writeLines(enc2utf8(txt), file, useBytes = TRUE)
    }
  )

  invisible(script)
}
