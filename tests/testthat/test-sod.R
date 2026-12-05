test_that("SOD pipeline recovers the simulated activities (3 plates), all within the calibration range", {
  st <- S$sod
  cal_layout <- ex_layout(st$cal_layout)
  expect_equal(sod_validate_plate(cal_layout, "calibration")$distinct_standards, 7)
  for (s in st$smp_layouts) sod_validate_plate(ex_layout(s), "samples")

  cal <- enz_import_varioskan(ex(st$cal_file), cal_layout, TRUE)
  smp <- ex_import_plates(st$smp_files, st$smp_layouts, function(f, l) enz_import_varioskan(f, l, TRUE))
  w <- sod_select_window(cal$data_long$Time_min, 4, 28)
  expect_equal(w$n, 25)

  fit <- sod_fit_calibration(sod_calculate_regression(cal$data_long, w))
  expect_equal(fit$sod50, 1, tolerance = 0.15)
  expect_false(any(fit$standards$In_working_range[fit$standards$Concentration_U_mL >= 5]))

  ids <- ex_ids(st$smp_layouts, sod_sample_ids)
  res <- sod_calculate_activity(
    sod_calculate_regression(smp$data_long, sod_select_window(smp$data_long$Time_min, 4, 28)), fit,
    example_sample_table(ids, st$dilution, st$volume), standard_volume_uL = st$standard_volume
  )
  expect_named(res$info$reference, c("Plate 1", "Plate 2", "Plate 3"))
  expect_true(all(res$replicates$Status == "OK"))
  means <- sod_create_mean_results(res$replicates)
  x <- true_of(means, "Mean SOD activity (U/mL)", "SOD activity (U/mL)")
  expect_true(all(rel_err(x$est, x$true) < 0.15))
})

test_that("SOD layouts require both blanks and reject 'Blank'", {
  pl <- create_plate()
  pl[1, "01"] <- "Blank"; pl[1, "02"] <- "S1"
  expect_error(sod_validate_plate(plate_to_long(pl), "samples"), "ambiguous")
  pl[1, "01"] <- "Blank1"
  expect_error(sod_validate_plate(plate_to_long(pl), "samples"), "Blank2")
})

test_that("the dilution linearity check flags inconsistent dilutions", {
  m <- data.frame(SampleID = c("A_d32", "A_d64", "B_d32", "B_d64"),
                  `Mean SOD activity (U/mL)` = c(10, 10.5, 10, 16), check.names = FALSE)
  chk <- sod_dilution_check(m)
  expect_equal(chk$Consistent, c("Yes", "No"))
})


## Plates with blanks, standards and samples (any combination) ------------

sod_ex_files <- function() c(S$sod$cal_file, S$sod$smp_files)
sod_ex_plates <- function() lapply(c(S$sod$cal_layout, S$sod$smp_layouts), example_layout)

test_that("SOD: a plate of standards and several plates of samples (example dataset)", {
  st <- S$sod
  table <- example_sample_table(ex_ids(st$smp_layouts, sod_sample_ids), st$dilution, st$volume)
  res <- beatox_sod(
    files = lapply(sod_ex_files(), ex), layouts = sod_ex_plates(), sample_table = table,
    standard_volume = st$standard_volume
  )
  expect_named(res$calibration, "1")
  expect_equal(res$calibration[["1"]]$sod50, 1, tolerance = 0.15)
  expect_true(all(grepl("^P[234]-", res$replicates$Well)))
  x <- true_of(res$means, "Mean SOD activity (U/mL)", "SOD activity (U/mL)")
  expect_true(all(rel_err(x$est, x$true) < 0.15))
})

test_that("SOD: several plates of standards, one calibration curve per plate", {
  st <- S$sod
  files <- lapply(sod_ex_files()[c(1, 2, 1, 3)], ex)
  layouts <- sod_ex_plates()[c(1, 2, 1, 3)]
  ids <- unique(c(sod_sample_ids(ex_layout(st$smp_layouts[1])), sod_sample_ids(ex_layout(st$smp_layouts[2]))))
  table <- example_sample_table(ids, st$dilution, st$volume)
  expect_error(beatox_sod(files = files, layouts = layouts, sample_table = table), "choose the calibration curve")
  res <- beatox_sod(
    files = files, layouts = layouts, sample_table = table, curve_for = c(1, 1, 3, 3),
    standard_volume = st$standard_volume
  )
  expect_named(res$calibration, c("1", "3"))
  expect_equal(res$calibration[["1"]]$sod50, res$calibration[["3"]]$sod50)
  expect_true("Curve - plate 3" %in% names(res$calibration_parameters))
})

test_that("SOD: a plate with standards and samples is valid; a plate of blanks only is not", {
  p <- create_plate()
  p[1, PLATE_COLUMNS[1:6]] <- list("Blank1", "Blank1", "Blank2", "Std5", "Std2.5", "S1")
  v <- sod_validate_plate(plate_to_long(p), "plate")
  expect_equal(v$standard_wells, 2)
  expect_equal(v$sample_wells, 1)
  q <- create_plate()
  q[1, PLATE_COLUMNS[1:2]] <- list("Blank1", "Blank2")
  expect_error(sod_validate_plate(plate_to_long(q), "plate"), "only Blank")
})
