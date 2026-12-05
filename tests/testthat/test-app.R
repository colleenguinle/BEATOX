test_that("the user interface is built without error", {
  ui <- app_ui(NULL)
  expect_s3_class(ui, "shiny.tag.list")
  html <- as.character(ui)
  for (tab in c("Proteins", "AChE activity", "GST activity", "SOD activity", "LOOH", "Statistical models")) {
    expect_match(html, tab, fixed = TRUE)
  }
})

test_that("the Statistical models server imports a data file", {
  shiny::testServer(stats_server, {
    f <- ex(S$stats_file)
    session$setInputs(stats_data_file = data.frame(
      name = "Statistics_example.csv", size = file.size(f),
      type = "text/csv", datapath = f, stringsAsFactors = FALSE
    ))
    expect_equal(stats_imported()$variables, c("Proteins", "CAT", "AChE", "GST", "SOD", "LOOH"))
  })
})

test_that("the complete server starts without error", {
  expect_silent(shiny::testServer(app_server, {
    session$flushReact()
  }))
})

test_that("the example mode opens with every module loaded and runs end to end", {
  ui <- as.character(app_ui(NULL, example = TRUE))
  expect_false(grepl("BEATOX \u2013 example", ui, fixed = TRUE))
  expect_match(ui, "example-banner", fixed = TRUE)
  expect_match(ui, "Example dataset", fixed = TRUE)

  srv <- function(input, output, session) app_server(input, output, session, example = TRUE)
  shiny::testServer(srv, {
    expect_match(output$prot_plate_smp_status, "Plate 4")
    # permutation test unchecked by default in example mode (3 tanks per condition)
    expect_false(isTRUE(input$stats_robustness))
    session$setInputs(prot_include_blank = FALSE, prot_r2_threshold = 0.975, prot_include_outside = FALSE)
    session$setInputs(prot_calculate_calibration = 1)
    session$setInputs(prot_calculate_protein = 1)
    # plate 1: standards of the curve; plates 2-4: samples
    expect_match(output$prot_protein_info_text, "Plate 2: .*Plate 3: .*Plate 4:")
    expect_match(output$prot_range_warning$html, "P2-E08")

    session$setInputs(`ache-r2_threshold` = 0.98, `ache-min_points` = 5, `ache-window_start` = 2, `ache-window_end` = 15)
    session$setInputs(`ache-run_regression` = 1)
    expect_match(output[["ache-r2_warning"]]$html, "P2-D01")

    session$setInputs(sod_window_start = 4, sod_window_end = 28, sod_cal_well_r2 = 0.98,
                      sod_smp_well_r2 = 0.98, sod_inhibition_min = 10, sod_inhibition_max = 80,
                      sod_curve_r2 = 0.98, sod_standard_volume = 10, sod_include_outside = FALSE)
    session$setInputs(sod_run_cal_regression = 1)
    session$setInputs(sod_run_smp_regression = 1)
    session$setInputs(sod_calculate_activity = 1)
    expect_match(output$sod_range_warning$html, "All technical replicates fall within")

    session$setInputs(looh_include_blank = TRUE, looh_r2_threshold = 0.99,
                      looh_standard_volume = 5, looh_include_outside = FALSE)
    session$setInputs(looh_calculate_calibration = 1)
    session$setInputs(looh_calculate_tbh = 1)
    session$setInputs(looh_protein_source = "tab")
    session$setInputs(looh_calculate_final = 1)
    expect_match(output$looh_final_message$html, "successfully")

    expect_match(output$stats_import_status$html, "72")
  })
})

test_that("the permutation test is optional and unchecked by default", {
  for (ex_mode in c(FALSE, TRUE)) {
    h <- as.character(stats_tab_ui(example = ex_mode))
    box <- regmatches(h, regexpr("<input[^>]*stats_robustness[^>]*>", h))
    expect_length(box, 1)
    expect_false(grepl("checked", box))
  }
})
