test_that("dilution factors are parsed in every accepted notation", {
  expect_equal(parse_dilution(c("16", "1/16", "0.0625", "1:16", "x16", "16x", "1")),
               c(16, 16, 16, 16, 16, 16, 1))
  expect_true(is.na(parse_dilution("abc")))
  expect_equal(parse_dilution("2,5"), 2.5)
})

test_that("the R2 acceptance rule rounds to 2 decimals", {
  expect_true(r2_ok(0.9769, 0.975))
  expect_false(r2_ok(0.9749, 0.975))
  expect_false(r2_ok(0.9769, 0.98))  # no rounding
  expect_false(r2_ok(NA, 0.98))
  expect_true(r2_ok(0.99, NA))
})

test_that("text cleaning removes invisible characters", {
  expect_equal(clean_text(c(" A ", "​B", "  ")), c("A", "B", NA))
  expect_equal(to_numeric(c("1,5", "2.5", "x")), c(1.5, 2.5, NA))
})

test_that("calibration range status is assigned correctly", {
  expect_equal(range_status(c(NA, 0.1, 1, 3), 0.2, 2),
               c("Invalid: no value", "Below calibration range", "OK", "Above calibration range"))
})

test_that("plate layouts are converted to the long format", {
  pl <- create_plate()
  pl[1, "01"] <- "Blank"
  pl[8, "12"] <- " S1 "
  long <- plate_to_long(pl)
  expect_equal(nrow(long), 96)
  expect_equal(long$SampleID[long$Well == "A01"], "Blank")
  expect_equal(long$SampleID[long$Well == "H12"], "S1")
})

test_that("sample tables are validated", {
  st <- example_sample_table(c("A", "B"), c("4", "0"), c(5, 5))
  expect_error(validate_sample_table(st, c("A", "B")), "Invalid")
  st$Dilution_factor[2] <- "1/2"
  expect_equal(validate_sample_table(st, c("A", "B"))$`Dilution factor used`, c(4, 2))
  expect_error(validate_sample_table(st, c("A", "C")), "No dilution factor")
})

test_that("example files are available", {
  files <- beatox_example_file()
  needed <- unlist(lapply(EXAMPLE_SETTINGS[c("proteins", "AChE", "GST", "sod", "looh")], function(m) {
    unlist(m[grepl("file|files|before|after", names(m))])
  }))
  expect_true(all(c(needed, EXAMPLE_SETTINGS$stats_file, EXAMPLE_SETTINGS$layouts_file) %in% files))
  expect_error(beatox_example_file("nope.xlsx"), "Unknown example file")
})

test_that("the version shown in the app matches the package version", {
  expect_equal(APP_VERSION, paste("BEATOX", as.character(utils::packageVersion("BEATOX"))))
})
