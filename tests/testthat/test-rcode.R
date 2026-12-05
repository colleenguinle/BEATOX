# The R code module must write a script that reproduces exactly the
# results of the application. The example dataset is processed in every
# module (with removals of wells and of a value), the script is generated
# from the analysis log, run, and its results are compared with those of
# the application.

test_that("the generated R script reproduces the results of every module", {
  skip_on_cran()
  lg <- analysis_log_new()
  app <- list()

  # ---- Proteins: one technical replicate removed ----------------------
  # Plain (non-module) servers are wrapped; their internal reactives are
  # reached through the environment of the function they registered in
  # the analysis log.
  wrap <- function(fun, ...) {
    extra <- list(...)
    function(input, output, session) do.call(fun, c(list(input, output, session), extra, list(log = lg)))
  }
  inner <- function(name) environment(lg$getter(name))

  shiny::testServer(wrap(proteins_server, example = TRUE), {
    session$setInputs(prot_include_blank = FALSE, prot_r2_threshold = 0.975, prot_include_outside = FALSE)
    session$setInputs(prot_calculate_calibration = 1)
    session$setInputs(prot_cal_table_rows_selected = 2L, prot_remove_cal_points = 1)
    session$setInputs(prot_calculate_protein = 1)
    session$setInputs(prot_replicate_table_rows_selected = 1L, prot_remove_replicates = 1)
    e <- inner("proteins")
    app$prot <<- e$prot_mean_results()
    app$prot_tab <<- e$prot_tab_means()
  })
  tab_means <- shiny::reactive(app$prot_tab)

  # ---- AChE: well with an air bubble removed after the regression ----
  shiny::testServer(ache_module_server, args = list(
    id = "ache", tab_means = tab_means, example = TRUE, log = lg
  ), {
    session$setInputs(r2_threshold = 0.98, min_points = 5, window_start = 2, window_end = 15, automatic = FALSE,
                      extinction_coefficient = 13.6, total_volume = 300, optical_path = 0.8)
    session$setInputs(run_regression = 1)
    session$setInputs(regression_table_rows_selected = which(regression_display()$Well == "P2-D01"),
                      remove_regression_wells = 1)
    session$setInputs(calculate_activity = 1)
    session$setInputs(protein_source = "tab", calculate_specific_activity = 1)
    app$ache <<- specific_data()
  })

  # ---- GST: replicate without extract removed ------------------------
  shiny::testServer(gst_module_server, args = list(
    id = "gst", tab_means = tab_means, example = TRUE, log = lg
  ), {
    session$setInputs(r2_threshold = 0.98, min_points = 5, window_start = 2, window_end = 5, automatic = TRUE,
                      extinction_coefficient = 9.6, total_volume = 198, optical_path = 0.5)
    session$setInputs(run_regression = 1)
    session$setInputs(calculate_activity = 1)
    session$setInputs(replicate_table_rows_selected = which(replicate_display()$Well == "P1-A12"),
                      remove_replicates = 1)
    session$setInputs(protein_source = "tab", calculate_specific_activity = 1)
    app$gst <<- specific_data()
  })

  # ---- Catalase: measurement with a delayed start removed ------------
  shiny::testServer(cat_module_server, args = list(
    id = "cat", tab_means = tab_means, example = TRUE, log = lg
  ), {
    session$setInputs(total_volume = 500, window_start = 0, window_end = 1,
                      min_points = 5, r2_threshold = 0.98, automatic = FALSE,
                      extinction_coefficient = 43.6, optical_path = 1)
    session$setInputs(run_regression = 1)
    session$setInputs(regression_table_rows_selected = which(regression_display()$Measurement == "T5-I2"),
                      remove_regression = 1)
    session$setInputs(calculate_activity = 1)
    session$setInputs(protein_source = "tab", calculate_specific_activity = 1)
    app$cat <<- specific_data()
  })

  # ---- SOD: one calibration well removed ------------------------------
  shiny::testServer(wrap(sod_server, prot_tab_means = tab_means, example = TRUE), {
    session$setInputs(sod_window_start = 4, sod_window_end = 28, sod_cal_well_r2 = 0.98,
                      sod_smp_well_r2 = 0.98, sod_inhibition_min = 10, sod_inhibition_max = 80,
                      sod_curve_r2 = 0.98, sod_standard_volume = 10, sod_include_outside = FALSE)
    session$setInputs(sod_run_cal_regression = 1)
    session$setInputs(sod_cal_regression_table_rows_selected = 3L, sod_remove_cal_reg_wells = 1)
    session$setInputs(sod_run_smp_regression = 1)
    session$setInputs(sod_calculate_activity = 1)
    session$setInputs(sod_protein_source = "tab", sod_calculate_specific_activity = 1)
    app$sod <<- inner("sod")$sod_specific_data()
  })

  # ---- LOOH ------------------------------------------------------------
  shiny::testServer(wrap(looh_server, prot_tab_means = tab_means, example = TRUE), {
    session$setInputs(looh_include_blank = TRUE, looh_r2_threshold = 0.99,
                      looh_standard_volume = 5, looh_include_outside = FALSE)
    session$setInputs(looh_calculate_calibration = 1)
    session$setInputs(looh_calculate_tbh = 1)
    session$setInputs(looh_protein_source = "tab", looh_calculate_final = 1)
    app$looh <<- inner("looh")$looh_final_data()
  })

  # ---- Statistical models: one value removed, then IBR-T -------------
  shiny::testServer(wrap(stats_server, example = TRUE), {
    session$setInputs(stats_reference = "Control", stats_alpha = "0.05",
                      stats_comparisons = "reference", stats_robustness = FALSE,
                      stats_ignore_tank = FALSE, stats_variance_model = "common", stats_fdr = FALSE)
    session$setInputs(stats_variable = "LOOH")
    e <- inner("stats")
    v <- e$stats_values_current()
    session$setInputs(stats_values_table_rows_selected = which(v$Sample == "T5-I3"),
                      stats_removal_reason = "Technical problem (test)", stats_remove_values = 1)
    app$stats <<- e$stats_summary()
  })

  states <- stats::setNames(lapply(lg$names(), lg$state), lg$names())
  expect_setequal(names(Filter(Negate(is.null), states)),
                  c("proteins", "catalase", "ache", "gst", "sod", "looh", "stats"))
  expect_equal(states$catalase$removed_measurements, "T5-I2")
  expect_length(states$proteins$removed_wells, 1)
  expect_length(states$proteins$removed_calibration_wells, 1)
  expect_equal(states$ache$removed_regression_wells, "P2-D01")
  expect_equal(states$gst$removed_wells, "P1-A12")
  expect_length(states$sod$removed_calibration_wells, 1)
  expect_equal(states$stats$exclusions$Sample, "T5-I3")

  script <- rcode_generate(states, example = TRUE)
  expect_match(script, "library(BEATOX)", fixed = TRUE)

  env <- new.env()
  eval(parse(text = script, encoding = "UTF-8"), envir = env)

  same <- function(a, b, cols) {
    a <- as.data.frame(a)[order(a$SampleID), cols, drop = FALSE]
    b <- as.data.frame(b)[order(b$SampleID), cols, drop = FALSE]
    rownames(a) <- rownames(b) <- NULL
    expect_equal(a, b, tolerance = 1e-10)
  }
  same(env$prot$means, app$prot, c("SampleID", "Mean protein concentration (mg/mL)", "N_used"))
  same(env$ache$specific, app$ache, c("SampleID", "AChE specific activity (nmol ASCh/min/mg proteins)"))
  same(env$gst$specific, app$gst, c("SampleID", "GST specific activity (nmol GS-DNB/min/mg proteins)"))
  same(env$catalase$specific, app$cat, c("SampleID", CAT_SPECIFIC_COL))
  same(env$sod$specific, app$sod, c("SampleID", "SOD specific activity (U/mg proteins)"))
  same(env$looh$final, app$looh, c("SampleID", "LOOH (nmol TBH/mg proteins)"))

  cols <- c("Variable", "F", "p value", "Significant comparisons")
  expect_equal(env$stats$summary[, cols], app$stats[, cols], tolerance = 1e-8)
})


test_that("the IBR-T index follows the calculation steps", {
  # Two treatments vs control: means of the model and comparisons
  mk <- function(est, p) list(
    ok = TRUE, label = "R", levels = c("C", "T1", "T2"),
    condition_estimates = data.frame(Condition = c("C", "T1", "T2"), estimate = est),
    pairwise = data.frame(Group_1 = "C", Group_2 = c("T1", "T2"), `p adjusted` = p, check.names = FALSE)
  )
  res <- list(A = mk(c(10, 20, 5), c(0.01, 0.20)), B = mk(c(1, 1.5, 3), c(0.30, 0.001)))
  res$A$label <- "A"
  res$B$label <- "B"
  out <- ibrt_calculate(res, "C", 0.05)

  # SD over all conditions, reference included (Catteau et al. 2023, Fig. 2)
  yA <- log10(c(20, 5) / 10)
  aA <- yA / sd(c(0, yA))
  yB <- log10(c(1.5, 3) / 1)
  aB <- yB / sd(c(0, yB))
  expect_equal(out$indices$A, c(aA, aB))
  # T1: only A is significant; T2: only B
  expect_equal(out$ibrt$`IBR-T`, c(abs(aA[1]), abs(aB[2])))
  expect_false(any(grepl("IBRv2", names(out$ibrt))))
  # no significant response: IBR-T = 0
  res$A$pairwise$`p adjusted` <- c(0.5, 0.5)
  res$B$pairwise$`p adjusted` <- c(0.5, 0.5)
  expect_equal(ibrt_calculate(res, "C", 0.05)$ibrt$`IBR-T`, c(0, 0))
})

test_that("Y, SD of Y and A match the worked example of Catteau et al. (2023)", {
  # Fig. 2, amylase: means of sites A-D, reference value 42.54;
  # Y = -0.500, -0.090, -0.013, -0.116; SD(Y) = 0.205;
  # A = -2.437, -0.441, -0.063, -0.565
  res <- list(Amy = list(
    ok = TRUE, label = "Amy", levels = c("Ref", "A", "B", "C", "D"),
    condition_estimates = data.frame(Condition = c("Ref", "A", "B", "C", "D"),
                                     estimate = c(42.54, 13.455, 34.547, 41.297, 32.575)),
    pairwise = data.frame(Group_1 = "Ref", Group_2 = c("A", "B", "C", "D"),
                          `p adjusted` = c(0.001, 0.5, 0.5, 0.5), check.names = FALSE)
  ))
  out <- ibrt_calculate(res, "Ref", 0.05)
  expect_equal(round(out$indices$Y, 3), c(-0.500, -0.090, -0.013, -0.116))
  expect_equal(round(out$indices$`SD of Y`[1], 3), 0.205)
  expect_equal(round(out$indices$A, 3), c(-2.437, -0.441, -0.063, -0.565))
  # site A: IBR-T = |A| of the only variable retained (2.437, as in Fig. 2)
  expect_equal(round(out$ibrt$`IBR-T`[out$ibrt$Condition == "A"], 3), 2.437)
})


test_that("the application never loads resources from the internet", {
  html <- htmltools::renderTags(app_ui(NULL))
  deps <- htmltools::resolveDependencies(html$dependencies)
  hrefs <- unlist(lapply(deps, function(d) d$src$href))
  # relative paths (e.g. "shinyWidgets") are served locally by shiny;
  # only absolute addresses would load resources from the internet
  web <- hrefs[grepl("^(https?:)?//", hrefs)]
  expect_length(web, 0)
  expect_false(grepl("https?://(fonts|unpkg|cdn)", html$head))
})


test_that("the bibliography lists every cited reference in alphabetical order", {
  refs <- bibliography_table()
  expect_identical(order(tolower(refs$text)), seq_len(nrow(refs)))
  expect_true(all(!is.na(refs$doi) | !is.na(refs$url)))
  expect_false(grepl("Key references", as.character(stats_tab_ui())))
})

test_that("the star plot is drawn with the selected variables or with all the variables", {
  s <- beatox_stats(beatox_example_file("Statistics_example.csv"), reference = "Control")
  x <- beatox_ibrt(s)
  f <- tempfile(fileext = ".png")
  grDevices::png(f)
  expect_no_error(ibrt_plot_stars(x))
  expect_no_error(ibrt_plot_stars(x, all_variables = TRUE))
  grDevices::dev.off()
})
