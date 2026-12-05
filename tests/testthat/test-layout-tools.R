# Plate layouts read in Excel files and in data files, brush, context
# menu of the calibration plots, figure of the Excel exports
# (utils_layout_tools.R).

# Writes a workbook with one sheet per element of 'sheets' (data frames
# written without header) and returns its path.
write_raw_workbook <- function(sheets) {
  path <- tempfile(fileext = ".xlsx")
  wb <- openxlsx::createWorkbook()
  for (nm in names(sheets)) {
    openxlsx::addWorksheet(wb, nm)
    openxlsx::writeData(wb, nm, sheets[[nm]], colNames = FALSE)
  }
  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
  path
}

# Raw sheet of an example file (text, no header).
ex_raw <- function(f) read_raw_sheet(ex(f), 1)

# Sheet "Layout definitions" of a Varioskan export for a plate layout:
# for each plate row, a row of names (with the row letter), a row of
# groups and a row of dilutions.
varioskan_layout_sheet <- function(plate) {
  rows <- list(
    c("Name", "Plate 1", rep(NA, 11)),
    c("Plate template", "ANSI/SBS Standard, 96-well", rep(NA, 11)),
    rep(NA, 13),
    c(NA, as.character(1:12))
  )
  for (r in PLATE_ROWS) {
    v <- unlist(plate[plate$Row == r, PLATE_COLUMNS], use.names = FALSE)
    v[v == ""] <- NA
    rows <- c(rows, list(
      c(r, v),
      c(NA, ifelse(is.na(v), NA, "Group 1")),
      c(NA, ifelse(is.na(v), NA, "1:1"))
    ))
  }
  as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
}


test_that("a plate of names is read from a layout sheet", {
  plate <- example_layout("Proteins - calibration")
  read <- read_layout_matrix(as.data.frame(rbind(names(plate), as.matrix(plate)), stringsAsFactors = FALSE))
  expect_equal(plate_to_long(read), plate_to_long(plate))
})

test_that("a plate of numbers is not taken for a plate of names", {
  raw <- ex_raw(S$proteins$smp_files[1])
  expect_null(read_layout_matrix(raw))
})

test_that("the sheet 'Layout definitions' of a Varioskan export gives the plate layout", {
  sheet <- S$GST$smp_layouts[1]
  plate <- example_layout(sheet)
  path <- write_raw_workbook(list(
    `Absorbance 1` = ex_raw(S$GST$smp_files[1]),
    `Layout definitions` = varioskan_layout_sheet(plate)
  ))

  res <- annotated_layout(path)
  expect_match(res$where, "Layout definitions")
  expect_equal(plate_to_long(res$plate), plate_to_long(plate))

  # the import of the file gives the same data as the raw file
  a <- enz_import_varioskan(path, plate_to_long(res$plate), ignore_extra_wells = TRUE)
  b <- enz_import_varioskan(ex(S$GST$smp_files[1]), ex_layout(sheet), ignore_extra_wells = TRUE)
  expect_equal(a$data_long, b$data_long)
})

test_that("the default names of the Varioskan blanks are read as Blank", {
  p <- create_plate()
  p[1, PLATE_COLUMNS[1:4]] <- list("Blank1", "Blank2", "blank 3", "Un0001")
  q <- normalize_blank_names(p)
  expect_equal(unlist(q[1, PLATE_COLUMNS[1:4]], use.names = FALSE), c("Blank", "Blank", "Blank", "Un0001"))
})


test_that("a 'Layout' sheet gives the plate layout of a plate matrix file", {
  sheet <- S$proteins$smp_layouts[1]
  plate <- example_layout(sheet)
  data_raw <- ex_raw(S$proteins$smp_files[1])
  # the layout sheet comes first: it must not be read as absorbance values
  path <- write_raw_workbook(list(
    Layout = rbind(names(plate), as.matrix(plate)),
    `Absorbance 1` = data_raw
  ))
  res <- annotated_layout(path)
  expect_match(res$where, "Layout")
  expect_equal(plate_to_long(res$plate), plate_to_long(plate))

  a <- prot_import_endpoint(path, plate_to_long(res$plate))
  b <- prot_import_endpoint(ex(S$proteins$smp_files[1]), ex_layout(sheet))
  expect_equal(a$data_long, b$data_long)
})

test_that("a raw file without layout sheet is not taken for an annotated file", {
  expect_null(annotated_layout(ex(S$GST$smp_files[1])))
  expect_null(annotated_layout(ex(S$proteins$smp_files[1])))
  expect_error(annotated_layout_or_stop(ex(S$GST$smp_files[1]), "Data file"), "no plate layout was found")
})

test_that("long_to_plate is the inverse of plate_to_long", {
  plate <- example_layout(S$sod$smp_layouts[1])
  long <- plate_to_long(plate)
  long$SampleID[is.na(long$SampleID)] <- ""
  expect_equal(long_to_plate(long), plate)
})

test_that("the GST module reads the plate layout in the data files", {
  sheet <- S$GST$smp_layouts[1]
  path <- write_raw_workbook(list(
    `Absorbance 1` = ex_raw(S$GST$smp_files[1]),
    `Layout definitions` = varioskan_layout_sheet(example_layout(sheet))
  ))

  shiny::testServer(gst_module_server, args = list(id = "gst", tab_means = reactive(NULL)), {
    session$setInputs(layout_source = "files", n_smp_plates = 1)
    session$setInputs(varioskan_file = data.frame(
      name = "annotated.xlsx", size = file.size(path), type = "", datapath = path,
      stringsAsFactors = FALSE
    ))
    session$setInputs(import_data = 1)
    expect_false(is.null(imported_data()))
    expect_false(is.null(plate_validation()))
    expect_equal(
      smp$long() |> dplyr::filter(!is.na(SampleID)),
      ex_layout(sheet) |> dplyr::filter(!is.na(SampleID))
    )
  })
})


test_that("the calibration figure is added to the Excel export", {
  has_image <- function(wb) {
    path <- tempfile(fileext = ".xlsx")
    openxlsx::saveWorkbook(wb, path)
    any(grepl("^xl/media/.*\\.png$", utils::unzip(path, list = TRUE)$Name))
  }
  # next to the table of the calibration wells
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, "Calibration Curve")
  openxlsx::addWorksheet(wb, "Calibration Wells")
  openxlsx::writeData(wb, "Calibration Wells", data.frame(a = 1:3, b = 1:3))
  expect_equal(add_calibration_figure(wb, function() plot(1:10), list("Calibration Wells" = 2, "Calibration Curve" = 3)), "Calibration Wells")
  expect_equal(names(wb), c("Calibration Curve", "Calibration Wells"))
  expect_true(has_image(wb))
  # on its own sheet when no calibration sheet is exported
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, "Mean Results")
  expect_equal(add_calibration_figure(wb, function() plot(1:10)), "Calibration Curve - Figure")
  expect_true(has_image(wb))
})

test_that("the points of the calibration curves carry their well", {
  fit <- prot_fit_calibration(prot_build_calibration_points(
    prot_import_endpoint(ex(S$proteins$cal_file), ex_layout(S$proteins$cal_layout))$data_long
  ))
  # ggplot graphs carry their tooltip points (read by hover_capture())
  pts <- build_only(prot_plot_calibration(fit))$hover
  expect_gt(nrow(pts), 0)
  expect_true(all(pts$key %in% fit$points$Well))
})

test_that("the plate tables and the brush are in the interface", {
  html <- as.character(app_ui(NULL))
  expect_match(html, "plate-brush", fixed = TRUE)
  expect_match(html, "gst-layout_source", fixed = TRUE)
  expect_match(html, "data-menu-id=\"prot_cal_plot_rclick\"", fixed = TRUE)
  expect_match(html, "cal_figure", fixed = TRUE)
})
