test_that("Bradford pipeline recovers the simulated protein concentrations (3 plates)", {
  st <- S$proteins
  cal_layout <- ex_layout(st$cal_layout)
  expect_silent(prot_validate_plate(cal_layout, "calibration"))
  for (s in st$smp_layouts) expect_silent(prot_validate_plate(ex_layout(s), "samples"))

  cal <- prot_import_endpoint(ex(st$cal_file), cal_layout)
  smp <- ex_import_plates(st$smp_files, st$smp_layouts, prot_import_endpoint)
  expect_equal(cal$format, "Plate matrix (rows A-H, columns 1-12)")
  expect_equal(smp$n_plates, 3)
  expect_true(all(grepl("^P[123]-", smp$data_long$Well)))

  fit <- prot_fit_calibration(prot_build_calibration_points(cal$data_long))
  expect_gt(fit$r2, 0.98)
  expect_equal(fit$slope, 0.29, tolerance = 0.05)

  ids <- ex_ids(st$smp_layouts, prot_sample_ids)
  res <- prot_calculate_protein_concentration(smp$data_long, fit, example_sample_table(ids, st$dilution))
  expect_named(res$info$mean_blank, c("Plate 1", "Plate 2", "Plate 3"))
  # the double deposit is flagged above the calibration range
  expect_equal(res$replicates$Well[res$replicates$Status != "OK"], "P1-E08")

  means <- prot_create_mean_results(res$replicates)
  x <- true_of(means, "Mean protein concentration (mg/mL)", "Protein concentration (mg/mL)")
  # the Bradford response is slightly curved: small bias of the linear fit
  expect_lt(mean(rel_err(x$est, x$true)), 0.06)
  expect_true(all(rel_err(x$est, x$true) < 0.15))
})

test_that("invalid Bradford layouts are rejected", {
  pl <- create_plate()
  pl[1, "01"] <- "Std0.2"
  expect_error(prot_validate_plate(plate_to_long(pl), "calibration"), "Blank")
  pl[1, "02"] <- "Blank"; pl[1, "03"] <- "Sample1"
  expect_error(prot_validate_plate(plate_to_long(pl), "calibration"), "standards|Unrecognized")
})


## Plates with blanks, standards and samples (any combination) ------------

# The four cases: standards and samples on the same plate; a plate of
# standards and a plate of samples; a plate of standards and several
# plates of samples (example dataset); several plates of standards
# (analyses on several days).

ex_files <- function() c(S$proteins$cal_file, S$proteins$smp_files)
ex_plates <- function() lapply(c(S$proteins$cal_layout, S$proteins$smp_layouts), example_layout)
ex_table <- function() {
  example_sample_table(ex_ids(S$proteins$smp_layouts, prot_sample_ids), S$proteins$dilution)
}

test_that("a plate of standards and several plates of samples (example dataset)", {
  res <- beatox_proteins(
    files = lapply(ex_files(), ex), layouts = ex_plates(), sample_table = ex_table()
  )
  expect_named(res$calibration, "1")
  expect_gt(res$calibration[["1"]]$r2, 0.98)
  expect_equal(res$calibration_parameters$Parameter[1], "Slope (a)")
  # the samples of plates 2-4 (P2-, P3-, P4-) are calculated with the
  # curve of plate 1; same results as with the separate calculation
  st <- S$proteins
  cal <- prot_import_endpoint(ex(st$cal_file), ex_layout(st$cal_layout))
  smp <- ex_import_plates(st$smp_files, st$smp_layouts, prot_import_endpoint)
  fit <- prot_fit_calibration(prot_build_calibration_points(cal$data_long))
  ref <- prot_calculate_protein_concentration(smp$data_long, fit, ex_table())
  expect_equal(
    res$means$`Mean protein concentration (mg/mL)`,
    prot_create_mean_results(ref$replicates)$`Mean protein concentration (mg/mL)`
  )
  expect_true(all(grepl("^P[234]-", res$replicates$Well)))
})

test_that("a plate of standards and a plate of samples", {
  res <- beatox_proteins(
    files = lapply(ex_files()[1:2], ex), layouts = ex_plates()[1:2],
    sample_table = example_sample_table(
      prot_sample_ids(ex_layout(S$proteins$smp_layouts[1])), S$proteins$dilution
    )
  )
  expect_named(res$calibration, "1")
  expect_true(all(grepl("^P2-", res$replicates$Well)))
})

test_that("several plates of standards: one calibration curve per plate", {
  # plates 1 and 3: standards (same file), plates 2 and 4: samples
  files <- lapply(ex_files()[c(1, 2, 1, 3)], ex)
  layouts <- ex_plates()[c(1, 2, 1, 3)]
  table <- example_sample_table(
    unique(c(
      prot_sample_ids(ex_layout(S$proteins$smp_layouts[1])),
      prot_sample_ids(ex_layout(S$proteins$smp_layouts[2]))
    )),
    S$proteins$dilution
  )
  expect_error(
    beatox_proteins(files = files, layouts = layouts, sample_table = table),
    "choose the calibration curve"
  )
  res <- beatox_proteins(files = files, layouts = layouts, sample_table = table, curve_for = c(1, 1, 3, 3))
  expect_named(res$calibration, c("1", "3"))
  expect_equal(res$calibration[["1"]]$slope, res$calibration[["3"]]$slope)
  expect_true("Curve - plate 3" %in% names(res$calibration_parameters))
  expect_equal(unique(res$calibration_wells$Curve), c("Plate 1", "Plate 3"))
  # a removed standard (well of the regression) changes only its curve
  pts3 <- res$calibration[["3"]]$points
  res2 <- beatox_proteins(
    files = files, layouts = layouts, sample_table = table, curve_for = c(1, 1, 3, 3),
    removed_calibration_wells = pts3$Well[pts3$In_fit][1]
  )
  expect_equal(res2$calibration[["1"]]$slope, res$calibration[["1"]]$slope)
  expect_false(isTRUE(all.equal(res2$calibration[["3"]]$slope, res$calibration[["3"]]$slope)))
})

test_that("standards and samples on the same plate", {
  # simulated plate: Abs = 0.05 + 0.3 x [BSA]; sample S1 at 0.8 mg/mL
  p <- create_plate()
  p[p$Row == "A", PLATE_COLUMNS[1:3]] <- list("Blank", "Blank", "Blank")
  stds <- c(0.2, 0.4, 0.6, 1, 1.5, 2)
  for (j in seq_along(stds)) {
    p[p$Row %in% c("B", "C"), PLATE_COLUMNS[j]] <- paste0("Std", stds[j])
  }
  p[p$Row == "D", PLATE_COLUMNS[1:3]] <- list("S1", "S1", "S1")
  long <- plate_to_long(p)
  long <- long[!is.na(long$SampleID), ]
  conc <- ifelse(long$SampleID == "Blank", 0,
                 ifelse(long$SampleID == "S1", 0.8, prot_parse_concentration(long$SampleID)))
  abs_values <- 0.05 + 0.3 * conc
  raw <- rbind(paste0("Abs (", long$Well, ")"), as.character(abs_values))
  path <- tempfile(fileext = ".xlsx")
  openxlsx::write.xlsx(as.data.frame(raw), path, colNames = FALSE)

  res <- beatox_proteins(
    files = path, layouts = list(p),
    sample_table = data.frame(SampleID = "S1", Dilution_factor = "1")
  )
  expect_equal(res$calibration[["1"]]$slope, 0.3, tolerance = 1e-6)
  expect_equal(res$means$`Mean protein concentration (mg/mL)`, 0.8, tolerance = 1e-6)
  # the standards are not samples
  expect_equal(unique(res$replicates$SampleID), "S1")
})

test_that("a plate holding only blanks, or no plate with standards, is rejected", {
  p <- create_plate()
  p[1, "01"] <- "Blank"
  expect_error(prot_validate_plate(plate_to_long(p), "plate"), "only Blank")
  p[1, "02"] <- "S1"
  expect_silent(prot_validate_plate(plate_to_long(p), "plate"))
  expect_error(curve_assignment(1, integer(0)), "No plate contains standards")
  expect_equal(curve_assignment(3, 2L), c(2L, 2L, 2L))
  expect_equal(curve_assignment(4, c(1L, 3L), c(NA, 1, NA, 3)), c(1L, 1L, 3L, 3L))
})
