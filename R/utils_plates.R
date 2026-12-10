# Several samples plates per module ========================================
# A module can process up to MAX_SAMPLES_PLATES samples plates (e.g.,
# 72 extracts x 3 technical replicates = 216 wells, i.e., 3 plates).
# Rules:
#   - each samples plate has its own layout, its own data file(s) and
#     its own Blank wells: blank corrections are made plate by plate;
#   - the technical replicates of a sample must all be on the same
#     plate (a SampleID cannot appear on two plates);
#   - when there is more than one plate, the wells are named
#     "P<plate>-<well>" (e.g., "P2-A01") in every table, so that each
#     well keeps a unique name; with a single plate the wells keep
#     their usual names ("A01").

MAX_SAMPLES_PLATES <- 6L


# Well name with the plate prefix (only when there are several plates).
plate_well <- function(plate, well, n_plates) {
  if (n_plates <= 1) well else paste0("P", plate, "-", well)
}

# Plate number of a (possibly prefixed) well name; 1 without prefix.
plate_of <- function(well) {
  p <- suppressWarnings(as.integer(sub("^P([0-9]+)-.*$", "\\1", well)))
  ifelse(grepl("^P[0-9]+-", well), p, 1L)
}

# Well name without the plate prefix.
well_of <- function(well) {
  sub("^P[0-9]+-", "", well)
}

# Sort key of a (possibly prefixed) well: plate, then row and column.
well_rank <- function(well) {
  plate_of(well) * 1000L + match(well_of(well), ALL_WELLS)
}


# Applies 'fun' to the data of each plate (split on the plate prefix of
# the column 'Well'). Data frames returned by 'fun' are bound together;
# lists are merged element by element: data frames are bound, other
# values are kept as one element per plate (named "Plate <k>").
plate_apply <- function(data, fun, ...) {
  plates <- sort(unique(plate_of(data$Well)))
  if (length(plates) <= 1) {
    return(fun(data, ...))
  }
  res <- lapply(plates, function(p) {
    tryCatch(
      fun(data[plate_of(data$Well) == p, , drop = FALSE], ...),
      error = function(e) stop("Plate ", p, ": ", conditionMessage(e), call. = FALSE)
    )
  })
  if (is.data.frame(res[[1]])) {
    return(bind_rows(res))
  }
  out <- list()
  for (nm in names(res[[1]])) {
    items <- lapply(res, `[[`, nm)
    if (is.data.frame(items[[1]])) {
      out[[nm]] <- bind_rows(items)
    } else if (is.list(items[[1]])) {
      out[[nm]] <- lapply(names(items[[1]]), function(sub) {
        v <- lapply(items, `[[`, sub)
        if (all(vapply(v, function(x) length(x) == 1 && is.atomic(x), logical(1))) &&
            length(unique(unlist(v))) == 1) {
          v[[1]]
        } else {
          setNames(v, paste("Plate", plates))
        }
      })
      names(out[[nm]]) <- names(items[[1]])
    } else {
      out[[nm]] <- items
    }
  }
  out
}

# Text of a value that may differ between plates (named list).
plate_value_text <- function(x, fmt = function(v) as.character(v)) {
  if (is.list(x)) {
    paste0(names(x), ": ", vapply(x, function(v) paste(fmt(v), collapse = ", "), ""), collapse = "; ")
  } else {
    paste(fmt(x), collapse = ", ")
  }
}


# Combines the imports of several samples plates: wells are prefixed
# with the plate number when there are several plates.
combine_plate_imports <- function(results) {
  n <- length(results)
  tagged <- lapply(seq_len(n), function(k) {
    r <- results[[k]]
    r$data_long$Well <- plate_well(k, r$data_long$Well, n)
    if (!is.null(r$data_wide)) {
      wells <- setdiff(names(r$data_wide), "Time_min")
      names(r$data_wide)[match(wells, names(r$data_wide))] <- plate_well(k, wells, n)
    }
    if (!is.null(r$measured_wells)) r$measured_wells <- plate_well(k, r$measured_wells, n)
    if (length(r$ignored_wells) > 0) r$ignored_wells <- plate_well(k, r$ignored_wells, n)
    r
  })
  out <- list(
    per_plate = tagged,
    n_plates = n,
    data_long = bind_rows(lapply(tagged, `[[`, "data_long"))
  )
  if (!is.null(tagged[[1]]$data_wide)) {
    out$data_wide <- if (n == 1) {
      tagged[[1]]$data_wide
    } else {
      bind_rows(lapply(seq_len(n), function(k) {
        cbind(Plate = k, tagged[[k]]$data_wide)
      }))
    }
  }
  out$measured_wells <- unlist(lapply(tagged, `[[`, "measured_wells"))
  out$ignored_wells <- unlist(lapply(tagged, `[[`, "ignored_wells"))
  out
}

# Column labels of the summary tables ("Samples", or "Samples - plate k").
plate_labels <- function(n, label = "Samples") {
  if (n == 1) label else paste0(label, " - plate ", seq_len(n))
}


## UI of the sample plates (tab 01) and of their files (tab 02) ---------

# ns_prefix: id prefix of the module ("prot_", "sod_", "looh_", or
#            ns("") inside a Shiny module); ids are built as
#            <prefix>n_smp_plates, <prefix><table_id>[_k]
#            plate_label: "Samples plate" (default), or "Plate" in the
#            modules where a plate may hold standards and samples
#            intro: text under the number of plates (NULL: default text)
samples_plates_ui <- function(ns_prefix, table_id, validate_id, status_id,
                              help = "Enter or paste sample names directly into the 96-well plate.",
                              n = 1, brush_labels = "Blank", plate_label = "Plate",
                              intro = NULL) {
  n_id <- paste0(ns_prefix, "n_smp_plates")
  table_ids <- paste0(ns_prefix, table_id, c("", paste0("_", 2:MAX_SAMPLES_PLATES)))
  tagList(
    div(class = "input-third", numericInput(
      n_id, paste0("Number of ", tolower(plate_label), "s"),
      value = n, min = 1, max = MAX_SAMPLES_PLATES, step = 1
    )),
    if (is.null(intro)) p(em(
      "Use several plates when the samples do not fit on one plate. Each ",
      "plate needs its own Blank wells (blank corrections are made plate by ",
      "plate), and all the technical replicates of a sample must be on the ",
      "same plate. With several plates, the wells are named 'P<plate>-<well>' ",
      "(e.g., P2-A01) in the result tables."
    )) else intro,
    lapply(seq_len(MAX_SAMPLES_PLATES), function(k) {
      conditionalPanel(
        condition = sprintf("input['%s'] >= %d", n_id, k),
        h3(paste(plate_label, k)),
        p(help),
        plate_brush_ui(table_ids[k], brush_labels),
        div(class = "plate-hot", rHandsontableOutput(table_ids[k])),
        br()
      )
    }),
    actionButton(
      paste0(ns_prefix, validate_id),
      paste0("Validate ", tolower(plate_label), " layout(s)"),
      class = "btn-primary"
    ),
    br(), br(),
    verbatimTextOutput(paste0(ns_prefix, status_id))
  )
}

# One file input per samples plate (shown according to the number of plates).
samples_files_ui <- function(ns_prefix, file_id, label, layout_note = TRUE,
                             plate_label = "plate", narrow = TRUE) {
  n_id <- paste0(ns_prefix, "n_smp_plates")
  c(list(
    if (layout_note) conditionalPanel(
      condition = sprintf("input['%s'] == 'files'", paste0(ns_prefix, "layout_source")),
      div(
        class = "example-note",
        "Each file must contain a sheet whose name contains ", strong("Layout"),
        " with the plate layout."
      )
    )
  ), lapply(seq_len(MAX_SAMPLES_PLATES), function(k) {
    conditionalPanel(
      condition = sprintf("input['%s'] >= %d", n_id, k),
      div(class = if (narrow) "input-third" else NULL, fileInput(
        paste0(ns_prefix, file_id, if (k == 1) "" else paste0("_", k)),
        paste0(label, " (", plate_label, " ", k, ")"),
        accept = DATA_FILE_ACCEPT
      ))
    )
  }))
}


## Server of the sample plates --------------------------------------------
# Works in a classic server (prefix "prot_", ...) and inside a Shiny
# module (prefix ""). 'validate_one' validates the layout of one plate
# (long format) and returns the validation summary; 'print_one' prints
# it. Returns a list of reactives:
#   n()          number of samples plates in use
#   plates()     list of the plate layouts in use (wide, for exports)
#   long_k(k)    long layout of plate k (wells without prefix)
#   long()       long layout of all plates (prefixed wells)
#   validation() list of validations (NULL if not validated)
#   set_plates(list), set_n(n), validate()  (used by the example mode)
samples_plates_server <- function(input, output, session, prefix, table_id, validate_id,
                                  status_id, validate_one, print_one, n_default = 1L,
                                  module_key = NULL) {

  id <- function(x) paste0(prefix, x)
  table_ids <- paste0(prefix, table_id, c("", paste0("_", 2:MAX_SAMPLES_PLATES)))

  data_store <- reactiveVal(rep(list(create_plate()), MAX_SAMPLES_PLATES))
  render_tick <- reactiveVal(0)
  validation <- reactiveVal(NULL)

  n <- reactive({
    v <- input[[id("n_smp_plates")]]
    if (is.null(v) || is.na(v)) as.integer(n_default) else as.integer(max(1, min(MAX_SAMPLES_PLATES, round(v))))
  })

  lapply(seq_len(MAX_SAMPLES_PLATES), function(k) {
    output[[table_ids[k]]] <- renderRHandsontable({
      render_tick()
      plate_hot_table(isolate(data_store())[[k]])
    })

    observeEvent(input[[table_ids[k]]], {
      current <- hot_to_r(input[[table_ids[k]]])
      if (!is.null(current)) {
        all <- data_store()
        if (!identical(all[[k]], current)) {
          all[[k]] <- current
          data_store(all)
        }
      }
    })
  })

  # Plate k as entered in tab 01
  view_k <- function(k) data_store()[[k]]

  plates <- reactive(lapply(seq_len(n()), view_k))

  long_k <- function(k) plate_to_long(view_k(k))

  long <- reactive({
    nn <- n()
    bind_rows(lapply(seq_len(nn), function(k) {
      l <- plate_to_long(view_k(k))
      l$Well <- plate_well(k, l$Well, nn)
      l
    }))
  })

  do_validate <- function() {
    res <- validate_samples_layouts(lapply(seq_len(n()), long_k), validate_one)
    validation(res)
    invisible(res)
  }

  observeEvent(input[[id(validate_id)]], {
    tryCatch(
      {
        do_validate()
        showNotification(
          if (n() == 1) "Plate layout validated successfully."
          else paste0("The ", n(), " plate layouts were validated successfully."),
          type = "message"
        )
      },
      error = function(e) {
        validation(NULL)
        showNotification(conditionMessage(e), type = "error", duration = 10)
      }
    )
  })

  set_plates <- function(lst) {
    all <- data_store()
    all[seq_along(lst)] <- lst
    data_store(all)
    render_tick(isolate(render_tick()) + 1)
  }

  # Number of plates in use (numeric input of tab 01)
  set_n <- function(k) {
    updateNumericInput(session, id("n_smp_plates"), value = k)
  }

  # Plate layouts read in the data files (sheet "Layout definitions" of
  # the Varioskan exports, or "Layout"; tab 01 skipped): written in the
  # plate tables and validated. Stops with a message on error.
  from_files <- function(files, label = "Data file") {
    nn <- n()
    plates <- lapply(seq_len(nn), function(k) {
      p <- annotated_layout_or_stop(
        files[[k]], paste0(label, if (nn > 1) paste0(" (plate ", k, ")"))
      )$plate
      # Blank1, Blank2... (Varioskan default names) read as Blank, except SOD
      if (!identical(module_key, "SOD")) p <- normalize_blank_names(p)
      p
    })
    set_plates(plates)
    tryCatch(
      do_validate(),
      error = function(e) {
        validation(NULL)
        stop("Error while reading the plate layout from the data file(s): ", conditionMessage(e), call. = FALSE)
      }
    )
    invisible(plates)
  }

  output[[id(status_id)]] <- renderPrint({
    v <- validation()
    if (is.null(v)) {
      cat("Plate layout has not been validated yet.")
      return(invisible(NULL))
    }
    for (k in seq_along(v)) {
      if (length(v) > 1) cat("--- Plate", k, "---\n")
      print_one(v[[k]])
      if (length(v) > 1) cat("\n")
    }
  })

  list(
    n = n,
    plates = plates,
    long_k = long_k,
    long = long,
    validation = validation,
    set_plates = set_plates,
    set_n = set_n,
    from_files = from_files,
    validate = do_validate
  )
}


# Imports the data file(s) of every samples plate in use.
#   files : list with one element per plate (paths of the files)
#   fun   : function(file, plate_long) importing one plate
import_samples_plates <- function(sp, files, fun, label = "Sample file") {
  nn <- sp$n()
  if (length(files) < nn || any(vapply(files[seq_len(nn)], is.null, logical(1)))) {
    stop("Upload one data file per plate (", nn, " plate", if (nn > 1) "s", ").")
  }
  res <- lapply(seq_len(nn), function(k) {
    tryCatch(
      fun(files[[k]], sp$long_k(k)),
      error = function(e) stop(
        label, if (nn > 1) paste0(" (plate ", k, ")"), ": ", conditionMessage(e),
        call. = FALSE
      )
    )
  })
  combine_plate_imports(res)
}

# Paths of the uploaded files of the sample plates (NULL when missing).
samples_file_paths <- function(input, prefix, file_id) {
  lapply(seq_len(MAX_SAMPLES_PLATES), function(k) {
    f <- input[[paste0(prefix, file_id, if (k == 1) "" else paste0("_", k))]]
    if (is.null(f)) NULL else f$datapath
  })
}

# Plate layouts for the Excel exports (one sheet per plate).
add_plate_sheets <- function(add_sheet, plates, label = "Plate Layout - Samples") {
  if (length(plates) == 1) {
    add_sheet(label, plates[[1]])
  } else {
    for (k in seq_along(plates)) add_sheet(paste0(label, " ", k), plates[[k]])
  }
}

# Names of the uploaded files of the sample plates (for the R code module).
samples_file_names <- function(input, prefix, file_id, n) {
  vapply(seq_len(n), function(k) {
    f <- input[[paste0(prefix, file_id, if (k == 1) "" else paste0("_", k))]]
    if (is.null(f)) NA_character_ else f$name
  }, character(1))
}
