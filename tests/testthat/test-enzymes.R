run_enzyme <- function(assay, remove = character(0)) {
  st <- S[[assay]]
  cfg <- list(AChE = ACHE_ASSAY, GST = GST_ASSAY)[[assay]]
  for (s in st$smp_layouts) expect_silent(enz_validate_plate(ex_layout(s)))
  imp <- ex_import_plates(st$smp_files, st$smp_layouts, function(f, l) enz_import_varioskan(f, l, TRUE))
  reg <- enz_calculate_regression(imp$data_long, window_start = cfg$window_start, window_end = cfg$window_end)
  reg_used <- reg[!reg$Well %in% remove, ]
  blank <- enz_calculate_blank_correction(reg_used)
  ids <- ex_ids(st$smp_layouts, enz_sample_ids)
  act <- enz_calculate_enzyme_activity(
    blank, cfg$total_volume, cfg$epsilon, cfg$path,
    example_sample_table(ids, st$dilution, st$volume), assay_name = assay
  )
  rep <- enz_create_replicate_results(act, assay, DEFAULT_R2_THRESHOLD)
  list(imp = imp, reg = reg, blank = blank, means = enz_create_mean_results(rep, assay))
}

test_that("AChE pipeline flags the air bubble and recovers the simulated activities", {
  r <- run_enzyme("AChE")
  expect_equal(r$reg$Well[!r$reg$R2_OK], "P2-D01")
  # fixed window: the reading of the protocol without its first 2 minutes
  # (14 points); the automatic selection never goes outside the window
  smp <- r$reg$SampleID != "Blank"
  expect_true(all(r$reg$N[smp] == 14))
  expect_true(all(r$reg$Start_min[smp] == 2))
  auto <- enz_calculate_regression(r$imp$data_long, window_start = 2, window_end = 15, automatic = TRUE)
  expect_lt(mean(auto$N[smp] == 14), 0.8)
  expect_true(all(auto$Start_min >= 2 & auto$End_min <= 15, na.rm = TRUE))
  r <- run_enzyme("AChE", remove = "P2-D01")
  expect_equal(max(r$imp$data_long$Time_min), 15)
  expect_length(unique(r$blank$Mean_Blank_Slope), 3)
  x <- true_of(r$means, "Mean AChE activity (nmol ASCh/min/mL)", "AChE activity (nmol/min/mL)")
  # the simulated reactions slow down slightly: the measured rates are
  # a little below the true initial rates, as on real plates
  expect_lt(mean(rel_err(x$est, x$true)), 0.10)
  expect_true(all(rel_err(x$est, x$true) < 0.30))
})

test_that("GST pipeline: the well without extract is visible, then removed", {
  r <- run_enzyme("GST")
  expect_length(r$reg$Well[!r$reg$R2_OK], 0)
  smp <- r$reg$SampleID != "Blank"
  expect_true(all(r$reg$N[smp] == 7))
  ctrl <- r$blank[r$blank$SampleID == "T1-I3", ]
  expect_lt(ctrl$Corrected_Slope[ctrl$Well == "P1-A12"], 0.1 * max(ctrl$Corrected_Slope))
  r <- run_enzyme("GST", remove = "P1-A12")
  x <- true_of(r$means, "Mean GST activity (nmol GS-DNB/min/mL)", "GST activity (nmol/min/mL)")
  expect_lt(mean(rel_err(x$est, x$true)), 0.08)
  expect_true(all(rel_err(x$est, x$true) < 0.15))

  truth <- ex_truth()
  prot <- list(ok = TRUE, label = "test", notes = character(0),
               data = setNames(data.frame(truth$SampleID, truth$`Protein concentration (mg/mL)`),
                               c("SampleID", PROTEIN_VALUE_COLUMN)))
  sa <- enz_calculate_specific_activity(r$means, prot, "GST")
  expect_length(sa$missing, 0)
  col <- "GST specific activity (nmol GS-DNB/min/mg proteins)"
  expect_equal(sa$data[[col]], sa$data$`Mean GST activity (nmol GS-DNB/min/mL)` / sa$data[[PROTEIN_VALUE_COLUMN]])
})

test_that("the linear region selection prefers the longest near-optimal window", {
  x <- 0:20
  y <- c(0.1 + 0.05 * x[1:15], 0.1 + 0.05 * 14 + 0.005 * (x[16:21] - 14))
  set.seed(1)
  y <- y + rnorm(length(y), 0, 1e-4)
  sel <- enz_calculate_window_regression(x, y, min_points = 5)
  expect_equal(sel$Slope, 0.05, tolerance = 0.01)
  expect_gte(sel$N, 14)
})

test_that("protein matching reports similar but non-identical SampleIDs", {
  means <- data.frame(SampleID = c("Ctrl_1", "Ctrl_2"), x = 1:2)
  prot <- list(ok = TRUE, label = "t", notes = character(0),
               data = setNames(data.frame(c("ctrl 1", "Ctrl_2"), c(2, 3)), c("SampleID", PROTEIN_VALUE_COLUMN)))
  a <- attach_proteins(means, prot)
  expect_equal(a$missing, "Ctrl_1")
  expect_match(a$hints, "ctrl 1")
})

test_that("plate reader exports saved as .csv are imported like the Excel files", {
  st <- S$AChE
  xlsx <- ex(st$smp_files[1])
  sheet <- enz_find_absorbance_table(xlsx)$sheet
  raw <- read_raw_sheet(xlsx, sheet)
  csv <- withr::local_tempfile(fileext = ".csv")
  utils::write.table(raw, csv, sep = ";", row.names = FALSE, col.names = FALSE, na = "", quote = TRUE)
  a <- enz_import_varioskan(xlsx, ex_layout(st$smp_layouts[1]), ignore_extra_wells = TRUE)
  b <- enz_import_varioskan(csv, ex_layout(st$smp_layouts[1]), ignore_extra_wells = TRUE)
  expect_equal(b$data_long, a$data_long)
})

test_that("the kinetic of a well is drawn with the points of its regression", {
  st <- S$AChE
  imp <- ex_import_plates(st$smp_files, st$smp_layouts, function(f, l) enz_import_varioskan(f, l, TRUE))
  reg <- enz_calculate_regression(imp$data_long)
  well <- reg$Well[1]
  d <- imp$data_long[imp$data_long$Well == well, ]
  d <- d[order(d$Time_min), ]
  expect_equal(sum(kinetic_used_points(d$Time_min, reg[1, ])), reg$N[1])
  expect_no_error(enz_plot_kinetic(imp$data_long, reg, well, 405))
  expect_no_error(enz_plot_kinetic(imp$data_long, NULL, well, 405))
  expect_true(all(names(kinetic_well_choices(imp$data_long)) != ""))
})
