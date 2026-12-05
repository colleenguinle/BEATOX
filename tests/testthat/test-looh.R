looh_example <- function(volume = S$looh$volume) {
  st <- S$looh
  # plate 1: standards of the calibration curve; plates 2-4: samples
  sheets <- c(st$cal_layout, st$smp_layouts)
  sp <- list(n = function() length(sheets), long_k = function(k) ex_layout(sheets[k]))
  imp <- looh_import_plates(
    lapply(c(st$cal_before, st$smp_before), ex), lapply(c(st$cal_after, st$smp_after), ex), sp
  )
  fit <- looh_fit_calibration(looh_build_calibration_points(imp$cal_long))
  ids <- ex_ids(st$smp_layouts, looh_sample_ids)
  res <- looh_calculate_tbh(imp$smp_long, fit, example_sample_table(ids, st$dilution, volume), st$standard_volume)
  list(imp = imp, fit = fit, res = res)
}

test_that("LOOH pipeline recovers the simulated TBH equivalents (3 plates)", {
  for (s in S$looh$smp_layouts) looh_validate_plate(ex_layout(s), "samples")
  r <- looh_example()
  expect_equal(nrow(looh_to_wide_format(r$imp$cal_long)), 3)
  expect_length(r$imp$raw, 8)
  expect_gt(r$fit$r2, 0.99)
  expect_equal(r$fit$slope, 5e-4, tolerance = 0.05)

  means <- looh_create_mean_results(r$res$replicates)
  x <- true_of(means, "Mean TBH equivalents (µM)", "TBH equivalent (uM)")
  # end-point readings are noisier at low concentrations
  expect_lt(mean(rel_err(x$est, x$true)), 0.06)
  expect_true(all(rel_err(x$est, x$true) < 0.25))

  truth <- ex_truth()
  prot <- list(ok = TRUE, label = "t", notes = character(0),
               data = setNames(data.frame(truth$SampleID, truth$`Protein concentration (mg/mL)`),
                               c("SampleID", PROTEIN_VALUE_COLUMN)))
  fin <- looh_normalise_to_proteins(means, prot)$data
  expect_equal(fin$`LOOH (nmol TBH/mg proteins)`,
               fin$`Mean TBH equivalents (µM)` / fin[[PROTEIN_VALUE_COLUMN]])
})

test_that("a sample loaded with half the standard volume gets a volume factor of 2", {
  a <- looh_example(5)$res$replicates
  b <- looh_example(2.5)$res$replicates
  expect_equal(b$`TBH equivalents (µM)`, 2 * a$`TBH equivalents (µM)`)
})


## Plates with blanks, standards and samples (any combination) ------------

test_that("LOOH: example dataset with beatox_looh() (one plate of standards)", {
  st <- S$looh
  table <- example_sample_table(ex_ids(st$smp_layouts, looh_sample_ids), st$dilution, st$volume)
  res <- beatox_looh(
    files_before = lapply(c(st$cal_before, st$smp_before), ex),
    files_after = lapply(c(st$cal_after, st$smp_after), ex),
    layouts = lapply(c(st$cal_layout, st$smp_layouts), example_layout),
    sample_table = table, standard_volume = st$standard_volume
  )
  expect_named(res$calibration, "1")
  expect_equal(res$means, looh_create_mean_results(looh_example()$res$replicates))
})

test_that("LOOH: several plates of standards, one calibration curve per plate", {
  st <- S$looh
  idx <- c(1, 2, 1, 3)
  before <- lapply(c(st$cal_before, st$smp_before)[idx], ex)
  after <- lapply(c(st$cal_after, st$smp_after)[idx], ex)
  layouts <- lapply(c(st$cal_layout, st$smp_layouts)[idx], example_layout)
  ids <- unique(c(looh_sample_ids(ex_layout(st$smp_layouts[1])), looh_sample_ids(ex_layout(st$smp_layouts[2]))))
  table <- example_sample_table(ids, st$dilution, st$volume)
  expect_error(
    beatox_looh(before, after, layouts, table, standard_volume = st$standard_volume),
    "choose the calibration curve"
  )
  res <- beatox_looh(before, after, layouts, table, curve_for = c(1, 1, 3, 3), standard_volume = st$standard_volume)
  expect_named(res$calibration, c("1", "3"))
  expect_equal(res$calibration[["1"]]$slope, res$calibration[["3"]]$slope)
})
