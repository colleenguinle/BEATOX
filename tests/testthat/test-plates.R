test_that("plate prefixes of well names are handled", {
  expect_equal(plate_well(2, "A01", 2), "P2-A01")
  expect_equal(plate_well(1, "A01", 1), "A01")
  expect_equal(plate_of(c("A01", "P1-B02", "P3-H12")), c(1L, 1L, 3L))
  expect_equal(well_of(c("A01", "P2-B02")), c("A01", "B02"))
  expect_true(well_rank("P2-A01") > well_rank("P1-H12"))
})

test_that("plate_apply corrects each plate with its own blanks", {
  d <- data.frame(Well = c("P1-A01", "P1-A02", "P2-A01", "P2-A02"),
                  SampleID = c("Blank", "S1", "Blank", "S2"),
                  Slope = c(0.01, 0.05, 0.02, 0.05))
  bc <- enz_calculate_blank_correction(d)
  expect_equal(bc$Corrected_Slope[bc$SampleID == "S1"], 0.04)
  expect_equal(bc$Corrected_Slope[bc$SampleID == "S2"], 0.03)
})

test_that("the example has three samples plates per module and 72 extracts", {
  for (m in c("proteins", "AChE", "GST", "sod", "looh")) {
    expect_length(S[[m]]$smp_layouts, 3)
  }
  ids <- ex_ids(S$proteins$smp_layouts, prot_sample_ids)
  expect_length(ids, 72)
  expect_true(all(grepl("^T[1-9]-I[1-8]$", ids)))
  # replicates of a sample never on two plates
  per_plate <- lapply(S$proteins$smp_layouts, function(s) prot_sample_ids(ex_layout(s)))
  expect_equal(length(unlist(per_plate)), length(unique(unlist(per_plate))))
})

test_that("the generic formats of the templates are imported", {
  st <- S$AChE
  layout <- ex_layout(st$smp_layouts[1])
  a <- enz_import_varioskan(ex(st$smp_files[1]), layout, ignore_extra_wells = TRUE)
  b <- enz_import_varioskan(beatox_template_file("Template_kinetic_generic.xlsx"), layout, ignore_extra_wells = TRUE)
  expect_equal(b$data_long$Absorbance, a$data_long$Absorbance)
  expect_equal(b$data_long$Time_min, a$data_long$Time_min, tolerance = 1e-8)

  # times in seconds, plain well names "A1", h:mm:ss
  f <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("Time,A1,A2", "0:00:00,0.1,0.2", "0:00:30,0.2,0.3", "0:01:00,0.3,0.4"), f)
  pl <- plate_to_long(beatox_plate(A = c("Blank", "S1", rep("", 10))))
  x <- enz_import_varioskan(f, pl)
  expect_equal(sort(unique(x$data_long$Time_min)), c(0, 0.5, 1))
  expect_setequal(unique(x$data_long$Well), c("A01", "A02"))

  cal <- ex_layout(S$proteins$cal_layout)
  p1 <- prot_import_endpoint(ex(S$proteins$cal_file), cal)
  p2 <- prot_import_endpoint(beatox_template_file("Template_endpoint_plate.xlsx"), cal)
  expect_equal(p2$data_long$Absorbance, p1$data_long$Absorbance, tolerance = 1e-4)

  # cuvette template of the CAT activity module
  ct <- cat_import_combined(beatox_template_file("Template_kinetic_cuvette.xlsx"))
  tab <- cat_default_measurement_table(ct$measurements)
  expect_equal(sum(tab$SampleID == "Blank"), 2)
  expect_equal(tab$Sample_volume_uL[tab$Measurement == "Sample-3 10UL"], 10)
})
