# Catalase activity module: import of the two formats, measurement table,
# calculation steps and recovery of the simulated activities.

cat_example <- function() ex(S$catalase$file)

# Writes the kinetics of the example as one .csv file per measurement, in
# the format exported by the spectrophotometer ("NAME.TMC" title line,
# then "Time/s","Abs").
write_cat_files <- function(dir) {
  imp <- cat_import_combined(cat_example())
  paths <- character(0)
  for (m in imp$measurements) {
    d <- imp$data_long[imp$data_long$Measurement == m, ]
    path <- file.path(dir, paste0(m, ".CSV"))
    writeLines(c(
      paste0("\"", m, ".TMC\""), "\"Time/s\",\"Abs\"",
      paste0(sprintf("%.1f", d$Time_s), ",", sprintf("%.3f", d$Absorbance)), ""
    ), path)
    paths <- c(paths, path)
  }
  paths
}

test_that("the combined file is imported with the names of the measurements", {
  imp <- cat_import_combined(cat_example())
  expect_equal(imp$source, "combined")
  expect_equal(length(imp$measurements), 72 + 2 + 1)  # 72 extracts, 2 blanks, T7-I4 twice
  expect_true(all(c("Blank 1", "T1-I1", "T7-I4 5UL", "T7-I4 10UL") %in% imp$measurements))
  expect_true(all(imp$n_points == 25))
  expect_equal(range(imp$data_long$Time_s), c(0, 120))
  expect_equal(imp$data_long$Time_min, imp$data_long$Time_s / 60)
})

test_that("one file per measurement gives the same kinetics as the combined file", {
  dir <- withr::local_tempdir()
  paths <- write_cat_files(dir)
  writeLines("not a kinetic", file.path(dir, "notes.docx"))
  a <- cat_import_files(c(paths, file.path(dir, "notes.docx")))
  b <- cat_import_combined(cat_example())
  expect_equal(a$ignored, "notes.docx")
  expect_equal(a$measurements, b$measurements)
  expect_equal(a$data_long$Absorbance, b$data_long$Absorbance)
  # the name of the file is the name of the measurement
  expect_equal(a$files[1], "Blank 1.CSV")
})

test_that("semicolon-separated files with decimal commas and times in minutes are read", {
  f <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("Time (min);Abs", "0;1,200", "0,5;1,150", "1;1,100", "1,5;1,050", "2;1,000"), f)
  imp <- cat_import_files(f, "S1.csv")
  expect_equal(imp$measurements, "S1")
  expect_equal(imp$data_long$Time_s, c(0, 30, 60, 90, 120))
  expect_equal(imp$data_long$Absorbance, c(1.2, 1.15, 1.1, 1.05, 1))
})

test_that("the measurement table recognizes the Blank and the volumes written in the names", {
  tab <- cat_default_measurement_table(c("Blank 1", "Blank", "C4 1-13 10UL", "C4 1-13 5UL", "T1-I1"), 5)
  expect_equal(tab$SampleID, c("Blank", "Blank", "C4 1-13", "C4 1-13", "T1-I1"))
  # only "Blank" is recognized as the blank
  expect_equal(cat_default_measurement_table(c("BLANK", "blank"), 5)$SampleID, c("BLANK", "blank"))
  expect_equal(tab$Sample_volume_uL, c(5, 5, 10, 5, 5))
  chk <- cat_check_measurement_table(tab, 500)
  expect_equal(chk$`Buffer volume (µL)`, c(495, 495, 490, 495, 495))
  expect_true(all(chk$Status == "OK"))
  # no Blank: error
  tab2 <- tab[tab$SampleID != "Blank", ]
  expect_error(cat_validate_measurement_table(tab2, tab2$Measurement, 500), "Blank")
  # sample volume larger than the final volume: error
  tab$Sample_volume_uL[5] <- 600
  expect_error(cat_validate_measurement_table(tab, tab$Measurement, 500), "total volume")
})

test_that("the activity follows the formulas of the protocol", {
  t <- seq(0, 120, by = 5)
  long <- rbind(
    data.frame(Measurement = "Blank", Time_s = t, Absorbance = 1 - 0.002 * t / 60),
    data.frame(Measurement = "S1", Time_s = t, Absorbance = 1.1 - 0.2 * t / 60)
  )
  long$Time_min <- long$Time_s / 60
  tab <- data.frame(Measurement = c("Blank", "S1"), SampleID = c("Blank", "S1"),
                    Sample_volume_uL = 5, Dilution_factor = c("1", "2"), stringsAsFactors = FALSE)
  reg <- cat_calculate_regression(long, tab)
  expect_equal(reg$Slope, c(-0.002, -0.2))
  expect_equal(reg$N, c(13L, 13L))
  act <- cat_calculate_activity(cat_blank_correction(reg), tab, total_volume_uL = 500, epsilon = 43.6, optical_path = 1)
  dh2o2 <- 0.198 / 43.6                          # M/min
  u <- dh2o2 * 500e-6 * 1e6                      # µmol/min in the cuvette
  expect_equal(act[[CAT_RATE_COL]], dh2o2 * 1000)
  expect_equal(act$`CAT activity in the cuvette (U)`, u)
  expect_equal(act[[CAT_ACTIVITY_COL]], u / 0.005 * 2)
  # specific activity = U / (C prot x V sample), written per mL of extract
  src <- list(ok = TRUE, data = data.frame(SampleID = "S1", `Protein concentration (mg/mL)` = 2, check.names = FALSE), label = "test")
  spec <- cat_calculate_specific_activity(cat_create_mean_results(act), src)$data
  # replicates with the same volume are averaged
  act2 <- rbind(act, act)
  act2$Measurement[2] <- "S1 bis"
  expect_equal(cat_create_mean_results(act2)$N_measurements, 2)
  # different dilution factors: not averaged
  act2[["Dilution factor"]][2] <- 4
  expect_equal(cat_create_mean_results(act2)$N_measurements, c(1, 1))
  expect_equal(cat_several_volumes(cat_create_mean_results(act2)), "S1")
  expect_equal(spec[[CAT_SPECIFIC_COL]], u * 2 / (2 * 0.005))
})

test_that("the pipeline recovers the simulated activities", {
  res <- beatox_catalase(combined_file = cat_example())
  truth <- ex_truth()
  m5 <- res$means[res$means[["Sample volume (\u00b5L)"]] == 5, ]
  est <- m5[[paste("Mean", CAT_ACTIVITY_COL)]][match(truth$SampleID, m5$SampleID)]
  err <- rel_err(est, truth$`CAT activity (U/mL)`)
  names(err) <- truth$SampleID
  # delayed start of T5-I2: flagged (R² below the threshold) and underestimated
  expect_false(res$regression$R2_OK[res$regression$Measurement == "T5-I2"])
  expect_true(all(err[names(err) != "T5-I2"] < 0.05))
  expect_lt(stats::median(err), 0.02)
  # T7-I4 measured with 5 and 10 µL: not technical replicates, not averaged
  t7 <- res$means[res$means$SampleID == "T7-I4", ]
  expect_equal(nrow(t7), 2)
  expect_equal(t7$N_measurements, c(1, 1))
  expect_equal(sort(t7[["Sample volume (\u00b5L)"]]), c(5, 10))
  expect_equal(cat_several_volumes(res$means), "T7-I4")
  expect_equal(sum(res$regression$SampleID == "Blank"), 2)
  # the automatic selection of the window keeps T5-I2 above the threshold
  auto <- beatox_catalase(combined_file = cat_example(), automatic = TRUE)
  expect_true(auto$regression$R2_OK[auto$regression$Measurement == "T5-I2"])
  expect_gt(auto$regression$Start_min[auto$regression$Measurement == "T5-I2"], 0)
})

test_that("the kinetic plot is drawn", {
  res <- beatox_catalase(combined_file = cat_example())
  expect_no_error(cat_plot_kinetic(res$data, res$regression, "T1-I1"))
})
