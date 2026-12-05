# Statistical models - calculation functions =============================
# All function names, reactive values and input/output ids
# specific to this module use the "stats_" prefix.
# Input: ONE table (.csv, .txt, .xlsx, .xls), one row per
# individual, with the columns
# Sample | Condition | [Tank] | <response 1> | <response 2> ...
# 'Tank' is OPTIONAL: present when individuals were kept in tanks
# (laboratory exposures), absent otherwise (e.g., individuals
# collected in the field). Column order is free. Values are
# strictly positive: negative or zero values become NA (listed).
# Statistical strategy (pre-specified, identical for every study
# so that results are comparable; see the "Statistical strategy"
# tab of the application and the references therein):
# 1. Model of the experimental design: Condition = fixed effect;
# Tank = random effect when the Tank column is present
# (the tank is the experimental unit, Hurlbert 1984).
# 2. Distribution chosen by the type of response, not by
# transforming the data (Daniels et al. 2025): continuous,
# strictly positive responses -> Gamma GLMM with log link by
# default (Gaussian as documented alternative). The choice is
# checked with randomized quantile residuals (Dunn & Smyth
# 1996) and AIC, BEFORE looking at the treatment p-values.
# 3. Inference: Wald F and t tests with degrees of freedom at the
# level of the experimental units (tanks - conditions, or individuals -
# conditions), two-sided; each condition vs the reference
# (Holm) or all pairs (Tukey).
# 4. Effect sizes: % change vs the reference with CI, R² and ICC
# (Nakagawa et al. 2017).
# 5. Potential outliers flagged, removal optional and justified,
# sensitivity analysis.
# 6. Inter-individual variability: one dispersion per condition,
# likelihood ratio test, CV (Gamma) or SD (Gaussian) ratios.
# 7. Optional permutation test (robustness) and Benjamini-Hochberg
# correction across the panel of responses.
# Models: glmmTMB (Brooks et al. 2017).

STATS_REQUIRED_COLUMNS <- c("Sample", "Condition")
# Accepted names of the group column, in order of priority (lower case)
STATS_GROUP_NAMES <- c("group", "groupe", "condition", "site")
STATS_DEFAULT_ALPHA <- 0.05

STATS_FAMILIES <- c(
  "Gamma, log link (default for continuous positive variables)" = "gamma",
  "Gaussian, identity link" = "gaussian"
)
STATS_DEFAULT_FAMILY <- "gamma"

# Randomized quantile residuals beyond this value are flagged as
# potential outliers
STATS_EXTREME_RESIDUAL <- 2.5

# Indicators of a clear misfit of a distribution (used to SUGGEST a
# deviation from the default family, never applied automatically)
STATS_MISFIT_SKEW <- 1
STATS_MISFIT_KS_P <- 0.01

# Permutation test (robustness check)
STATS_N_PERMUTATIONS <- 9999
STATS_PERMUTATION_SEED <- 12345
STATS_MAX_EXACT <- 50000
# Standard deviation of the tank effect below which the fit is singular
# (variance between tanks estimated at zero).
STATS_SINGULAR_SD <- 1e-4

STATS_APP_VERSION <- APP_VERSION

# Display names of the variable columns of the standard table
# (matching is case-insensitive and ignores spaces/punctuation;
# any other column keeps its own name).
STATS_BIOMARKER_LABELS <- c(
  proteins = "Proteins",
  protein  = "Proteins",
  ache     = "AChE",
  gst      = "GST",
  sod      = "SOD",
  cat      = "CAT",
  looh     = "LOOH"
)

# Darker shade of each condition color (borders, error bars)
STATS_PALETTE_DARK <- c(
  "#3182bd", "#e6550d", "#31a354", "#756bb1",
  "#de2d26", "#41ab5d", "#d94801", "#636363"
)

STATS_PALETTE <- c(
  "#9ecae1", "#fdae6b", "#a1d99b", "#bcbddc",
  "#fc9272", "#c7e9c0", "#fdd0a2", "#d9d9d9"
)

STATS_FAMILY_LABELS <- c(gamma = "Gamma (log link)", gaussian = "Gaussian (identity link)")


## Colors of the conditions (all graphs of the module) --------------------
# The user chooses a palette (or enters one hexadecimal code per
# condition). A color is attached to the NAME of a condition, so a
# condition keeps the same color in every graph, even when another
# condition has no value for a given variable.

STATS_COLOUR_PALETTES <- c(
  "BEATOX (default, pastel)" = "default",
  "Okabe-Ito (color-blind safe)" = "okabe",
  "Set 2 (ColorBrewer)" = "set2",
  "Dark 2 (ColorBrewer)" = "dark2",
  "Paired (ColorBrewer)" = "paired",
  "Pastel 1 (ColorBrewer)" = "pastel1",
  "Tableau 10" = "tableau",
  "Viridis" = "viridis",
  "Grayscale" = "grey",
  "Custom: one hexadecimal code per group" = "custom"
)

# k colors of a named palette (base R grDevices, no extra package)
stats_palette_colours <- function(name, k) {
  if (k < 1) return(character(0))
  pal <- switch(
    name,
    okabe   = unname(grDevices::palette.colors(9, "Okabe-Ito"))[-1],
    set2    = unname(grDevices::palette.colors(8, "Set 2")),
    dark2   = unname(grDevices::palette.colors(8, "Dark 2")),
    paired  = unname(grDevices::palette.colors(12, "Paired")),
    pastel1 = unname(grDevices::palette.colors(9, "Pastel 1")),
    tableau = unname(grDevices::palette.colors(10, "Tableau 10")),
    viridis = grDevices::hcl.colors(max(k, 2), "Viridis"),
    grey    = grDevices::gray.colors(max(k, 2), start = 0.85, end = 0.35),
    STATS_PALETTE
  )
  # "#RRGGBBAA" -> "#RRGGBB"
  substr(toupper(rep_len(pal, k)), 1, 7)
}

# Darker shade of a color (borders, error bars)
stats_darken <- function(col, factor = 0.65) {
  m <- grDevices::col2rgb(col)
  grDevices::rgb(t(m * factor), maxColorValue = 255)
}

# Hexadecimal code entered by the user: "#1B9E77", "1b9e77" or "#abc"
stats_parse_hex <- function(x) {
  x <- toupper(gsub("\\s", "", as.character(x)))
  x[is.na(x)] <- ""
  x <- ifelse(nzchar(x) & !startsWith(x, "#"), paste0("#", x), x)
  short <- grepl("^#[0-9A-F]{3}$", x)
  x[short] <- paste0("#", gsub("(.)", "\\1\\1", substring(x[short], 2)))
  ifelse(grepl("^#[0-9A-F]{6}$", x), x, NA_character_)
}

# Colors of every condition: list(fill, dark, invalid)
#   conditions : all conditions of the imported table (in order)
#   palette    : element of STATS_COLOUR_PALETTES
#   custom     : named character vector of hexadecimal codes (custom)
stats_condition_colours <- function(conditions, palette = "default", custom = NULL) {
  k <- length(conditions)
  invalid <- character(0)
  if (identical(palette, "default") || is.null(palette)) {
    fill <- rep_len(STATS_PALETTE, k)
    dark <- rep_len(STATS_PALETTE_DARK, k)
  } else if (identical(palette, "custom")) {
    fill <- rep_len(STATS_PALETTE, k)
    entered <- if (is.null(custom)) rep(NA_character_, k) else unname(custom[conditions])
    parsed <- stats_parse_hex(entered)
    ok <- !is.na(parsed)
    fill[ok] <- parsed[ok]
    invalid <- conditions[!ok & !is.na(entered) & nzchar(trimws(entered))]
    dark <- stats_darken(fill)
    default_dark <- rep_len(STATS_PALETTE_DARK, k)
    dark[!ok] <- default_dark[!ok]
  } else {
    fill <- stats_palette_colours(palette, k)
    dark <- stats_darken(fill)
  }
  list(
    fill = setNames(fill, conditions),
    dark = setNames(dark, conditions),
    invalid = invalid
  )
}

# Colors of the levels drawn in one graph. Without user colors, the
# default palette is used in the order of the levels.
stats_cols <- function(levs, colours = NULL) {
  levs <- as.character(levs)
  k <- length(levs)
  fill <- rep_len(STATS_PALETTE, k)
  dark <- rep_len(STATS_PALETTE_DARK, k)
  if (!is.null(colours)) {
    hit <- levs %in% names(colours$fill)
    fill[hit] <- unname(colours$fill[levs[hit]])
    dark[hit] <- unname(colours$dark[levs[hit]])
  }
  list(fill = fill, dark = dark)
}


## Data import and validation ----------------------------------------------

stats_biomarker_label <- function(x) {
  key <- tolower(gsub("[^A-Za-z]", "", x))
  key <- sub("activity$", "", key)
  lab <- unname(STATS_BIOMARKER_LABELS[key])
  ifelse(is.na(lab), x, lab)
}


stats_detect_separator <- function(path) {
  header <- readLines(path, n = 1, warn = FALSE)
  if (length(header) == 0) {
    stop("The file is empty.")
  }
  counts <- c(
    semicolon = str_count(header, fixed(";")),
    tab = str_count(header, fixed("\t")),
    comma = str_count(header, fixed(","))
  )
  if (all(counts == 0)) {
    stop(
      "No column separator (';', tab or ',') found in the first ",
      "line of the file."
    )
  }
  c(semicolon = ";", tab = "\t", comma = ",")[[names(which.max(counts))]]
}


stats_read_table <- function(path, file_name) {
  ext <- tolower(tools::file_ext(file_name))

  if (ext %in% c("xlsx", "xls")) {
    raw <- read_excel(
      path,
      sheet = 1,
      col_types = "text",
      .name_repair = "minimal"
    )
  } else if (ext %in% c("csv", "txt", "tsv")) {
    sep <- stats_detect_separator(path)
    read_with <- function(encoding) {
      utils::read.table(
        path,
        sep = sep,
        header = TRUE,
        colClasses = "character",
        check.names = FALSE,
        quote = "\"",
        na.strings = c("", "NA", "NaN"),
        strip.white = TRUE,
        comment.char = "",
        fill = TRUE,
        blank.lines.skip = TRUE,
        fileEncoding = encoding
      )
    }
    # UTF-8 first (with or without BOM), then Windows/latin1
    # (French Excel exports) if the file is not valid UTF-8.
    raw <- tryCatch(
      read_with("UTF-8-BOM"),
      warning = function(w) read_with("latin1"),
      error = function(e) read_with("latin1")
    )
  } else {
    stop("Unsupported file format. Use .csv, .txt, .xlsx or .xls.")
  }

  as.data.frame(raw, stringsAsFactors = FALSE, check.names = FALSE)
}


# Tank names are text. "1", "1.0", "T1", "t1" and "T 1" all become
# "T1", so that both annotations ("T1, T2..." or "1, 2...") are
# accepted and can even be mixed in the same file.
stats_normalise_tank <- function(x) {
  x <- trimws(as.character(x))
  x[x == ""] <- NA_character_
  num <- !is.na(x) & grepl("^[0-9]+([.,]0+)?$", x)
  x[num] <- paste0("T", as.integer(to_numeric(x[num])))
  pref <- !is.na(x) & grepl("^[tT]\\s*[0-9]+$", x)
  x[pref] <- paste0("T", as.integer(sub("^[tT]\\s*", "", x[pref])))
  x
}


stats_prepare_data <- function(raw, positive_only = TRUE) {

  warnings <- character(0)

  if (!is.data.frame(raw) || nrow(raw) == 0) {
    stop("The table is empty.")
  }

  names(raw) <- trimws(as.character(names(raw)))
  unnamed <- is.na(names(raw)) | names(raw) == ""
  if (any(unnamed)) {
    raw <- raw[, !unnamed, drop = FALSE]
  }

  # The group column can be named 'Group', 'Groupe', 'Condition' or
  # 'Site' (case ignored). When several are present, the first one in
  # STATS_GROUP_NAMES is used and the others are treated as variables.
  lower <- tolower(names(raw))
  group_found <- STATS_GROUP_NAMES[STATS_GROUP_NAMES %in% lower]
  if (length(group_found) > 0) {
    original <- names(raw)[match(group_found, lower)]
    # A second column named 'Condition' would clash with the group
    clash <- match("condition", lower)
    if (group_found[1] != "condition" && !is.na(clash)) {
      names(raw)[clash] <- paste0(names(raw)[clash], " (not used as group)")
    }
    names(raw)[match(group_found[1], lower)] <- "Condition"
    lower <- tolower(names(raw))
    if (length(original) > 1) {
      warnings <- c(
        warnings,
        paste0(
          "Several group columns found: '", original[1], "' is used as the ",
          "group; ", paste0("'", original[-1], "'", collapse = ", "),
          " treated as variable column(s)."
        )
      )
    }
  }
  missing_id <- STATS_REQUIRED_COLUMNS[!tolower(STATS_REQUIRED_COLUMNS) %in% lower]
  if (length(missing_id) > 0) {
    stop(
      "Missing required column(s): ",
      paste(sub("Condition", "Group", missing_id), collapse = ", "),
      ". The table must contain the columns 'Sample' and 'Group' ",
      "(or 'Groupe', 'Condition' or 'Site'), 'Tank' when individuals were kept in ",
      "tanks, and one column per variable."
    )
  }
  names(raw)[match(tolower(STATS_REQUIRED_COLUMNS), lower)] <- STATS_REQUIRED_COLUMNS
  # Optional Tank column: its presence decides whether the tank
  # effect is part of the statistical model
  has_tank <- "tank" %in% lower
  if (has_tank) {
    names(raw)[match("tank", lower)] <- "Tank"
  }

  if (anyDuplicated(names(raw)) > 0) {
    stop(
      "Duplicated column names: ",
      paste(unique(names(raw)[duplicated(names(raw))]), collapse = ", "),
      "."
    )
  }

  variables <- setdiff(names(raw), c(STATS_REQUIRED_COLUMNS, "Tank"))
  if (length(variables) == 0) {
    stop("No variable column found besides 'Sample', 'Group' and 'Tank'.")
  }

  for (col in names(raw)) {
    raw[[col]] <- clean_text(raw[[col]])
  }

  all_empty <- apply(is.na(raw), 1, all)
  raw <- raw[!all_empty, , drop = FALSE]
  if (nrow(raw) == 0) {
    stop("The table does not contain any data row.")
  }

  no_sample <- is.na(raw$Sample)
  if (any(no_sample)) {
    raw$Sample[no_sample] <- paste0("Row_", which(no_sample))
    warnings <- c(
      warnings,
      paste0(sum(no_sample), " row(s) without Sample name renamed 'Row_<n>'.")
    )
  }

  for (id in c("Condition", if (has_tank) "Tank")) {
    missing_id_value <- is.na(raw[[id]])
    if (any(missing_id_value)) {
      warnings <- c(
        warnings,
        paste0(
          sum(missing_id_value), " row(s) without ", id, " ignored (Sample: ",
          paste(raw$Sample[missing_id_value], collapse = ", "), ")."
        )
      )
      raw <- raw[!missing_id_value, , drop = FALSE]
    }
  }
  if (nrow(raw) == 0) {
    stop(
      if (has_tank) "No row with both a Group and a Tank." else "No row with a Group."
    )
  }

  # Without a Tank column, each individual (biological replicate) is
  # its own experimental unit:
  # an internal identifier is used and the tank effect is absent.
  if (has_tank) {
    raw$Tank <- stats_normalise_tank(raw$Tank)
  }
  if (!has_tank) {
    raw$Tank <- paste0(".ind", seq_len(nrow(raw)))
  }

  # Each tank must belong to one condition only
  tank_conditions <- tapply(raw$Condition, raw$Tank, function(x) unique(x))
  shared <- tank_conditions[lengths(tank_conditions) > 1]
  if (has_tank && length(shared) > 0) {
    stop(
      "Each tank must belong to a single group. Tank(s) found in ",
      "several groups: ",
      paste0(
        names(shared), " (", vapply(shared, paste, character(1), collapse = ", "), ")",
        collapse = "; "
      ),
      ". Give each tank a unique name (e.g., 'Control_T1')."
    )
  }

  duplicated_samples <- unique(raw$Sample[duplicated(raw$Sample)])
  if (length(duplicated_samples) > 0) {
    warnings <- c(
      warnings,
      paste0(
        "Duplicated Sample name(s): ",
        paste(duplicated_samples, collapse = ", "),
        " (rows kept as distinct individuals)."
      )
    )
  }

  numeric_variables <- character(0)
  replaced <- list()

  for (v in variables) {
    txt <- raw[[v]]
    num <- to_numeric(txt)
    if (all(is.na(num))) {
      warnings <- c(
        warnings,
        paste0("Column '", v, "' contains no numeric value and was ignored.")
      )
      next
    }
    bad <- !is.na(txt) & is.na(num)
    if (any(bad)) {
      warnings <- c(
        warnings,
        paste0(
          "Column '", v, "': ", sum(bad),
          " non-numeric value(s) treated as missing (",
          paste(head(unique(txt[bad]), 5), collapse = ", "), ")."
        )
      )
    }
    # Variables are strictly positive: negative or zero
    # values are invalid measurements and become NA.
    # (positive_only = FALSE: any numeric value is kept, e.g. for the
    # variables of the Multivariate analyses module)
    non_positive <- !is.na(num) & num <= 0 & isTRUE(positive_only)
    if (any(non_positive)) {
      replaced[[v]] <- data.frame(
        Sample = raw$Sample[non_positive],
        Condition = raw$Condition[non_positive],
        Tank = if (has_tank) raw$Tank[non_positive] else NA_character_,
        `Variable` = stats_biomarker_label(v),
        `Original value` = num[non_positive],
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
      num[non_positive] <- NA
    }
    raw[[v]] <- num
    numeric_variables <- c(numeric_variables, v)
  }

  if (length(numeric_variables) == 0) {
    stop("No numeric variable column found.")
  }

  replaced <- if (length(replaced) > 0) {
    do.call(rbind, unname(replaced))
  } else {
    data.frame(
      Sample = character(0), Condition = character(0), Tank = character(0),
      `Variable` = character(0), `Original value` = numeric(0),
      check.names = FALSE, stringsAsFactors = FALSE
    )
  }
  if (nrow(replaced) > 0) {
    warnings <- c(
      warnings,
      paste0(
        nrow(replaced), " negative or zero value(s) replaced by NA ",
        "(see the table 'Invalid values replaced by NA')."
      )
    )
  }

  data <- data.frame(
    Row_ID = seq_len(nrow(raw)),
    Sample = raw$Sample,
    # Conditions keep their order of appearance in the file
    Condition = factor(raw$Condition, levels = unique(raw$Condition)),
    Tank = raw$Tank,
    stringsAsFactors = FALSE
  )
  for (v in numeric_variables) {
    data[[v]] <- raw[[v]]
  }

  if (nlevels(data$Condition) < 2) {
    warnings <- c(
      warnings,
      "Only one group found: at least two groups are needed to compare them."
    )
  }

  tanks_per_condition <- tapply(data$Tank, data$Condition, function(x) length(unique(x)))
  if (!has_tank) {
    # nothing to check at the tank level
  } else if (any(tanks_per_condition < 2)) {
    warnings <- c(
      warnings,
      paste0(
        "Group(s) with fewer than 2 tanks (cannot be analyzed): ",
        paste(names(tanks_per_condition)[tanks_per_condition < 2], collapse = ", "), "."
      )
    )
  } else if (any(tanks_per_condition < 3)) {
    warnings <- c(
      warnings,
      paste0(
        "Group(s) with only 2 tanks (low statistical power): ",
        paste(names(tanks_per_condition)[tanks_per_condition < 3], collapse = ", "), "."
      )
    )
  }

  if (!has_tank) {
    replaced$Tank <- NULL
  }

  list(
    data = data,
    variables = numeric_variables,
    warnings = warnings,
    replaced = replaced,
    has_tank = has_tank
  )
}


## Removed values (per variable) --------------------------------

stats_empty_exclusions <- function() {
  data.frame(
    Row_ID = integer(0),
    Variable = character(0),
    stringsAsFactors = FALSE
  )
}


stats_apply_exclusions <- function(data, excluded) {
  if (is.null(excluded) || nrow(excluded) == 0) {
    return(data)
  }
  for (v in unique(excluded$Variable)) {
    if (v %in% names(data)) {
      ids <- excluded$Row_ID[excluded$Variable == v]
      data[[v]][data$Row_ID %in% ids] <- NA
    }
  }
  data
}


## Formatting helpers ------------------------------------------------------

stats_format_p <- function(p) {
  out <- rep(NA_character_, length(p))
  ok <- !is.na(p)
  out[ok] <- ifelse(p[ok] < 1e-4, "< 0.0001", formatC(signif(p[ok], 4), digits = 4, format = "fg", flag = "#"))
  out[ok] <- sub("\\.$", "", trimws(out[ok]))
  out
}


stats_p_text <- function(p) {
  if (is.na(p)) return("p = NA")
  if (p < 1e-4) return("p < 0.0001")
  paste0("p = ", stats_format_p(p))
}


# Conventional stars (* p < 0.05, ** p < 0.01, *** p < 0.001); "ns" when
# p >= alpha (not significant at the chosen threshold).
stats_stars <- function(p, alpha = 0.05) {
  ifelse(
    is.na(p), NA_character_,
    ifelse(p >= alpha, "ns",
           ifelse(p < 0.001, "***",
                  ifelse(p < 0.01, "**", "*")))
  )
}


# Every statistic of this module is shown with the same number of
# significant digits (4): F = 3.480, p = 0.04153, change = 45.27 %.
# p-values below 0.0001 are written "< 0.0001". Display only:
# calculations keep their full precision.
STATS_DIGITS <- 4

stats_fmt <- function(x, digits = STATS_DIGITS) {
  out <- rep(NA_character_, length(x))
  ok <- !is.na(x) & is.finite(x)
  out[ok] <- formatC(signif(x[ok], digits), digits = digits, format = "fg", flag = "#")
  out[ok] <- sub("\\.$", "", trimws(out[ok]))
  out[!is.na(x) & is.infinite(x)] <- as.character(x[!is.na(x) & is.infinite(x)])
  out
}

# Percentages / proportions in sentences: tiny values written "< 0.01"
stats_pct_text <- function(x) {
  ifelse(is.na(x), "NA", ifelse(abs(x) < 0.01, "< 0.01", stats_fmt(x)))
}

stats_df_text <- function(df) {
  ifelse(abs(df - round(df)) < 1e-8, as.character(round(df)), stats_fmt(df))
}

# Syntax recommended for publications: F(df1, df2) = value
stats_F_text <- function(F, df1, df2) {
  paste0("F(", stats_df_text(df1), ", ", stats_df_text(df2), ") = ", stats_fmt(F))
}

stats_chi2_text <- function(chi2, df) {
  paste0("\u03c7\u00b2(", stats_df_text(df), ") = ", stats_fmt(chi2))
}

# p-value columns (names starting with "p " or "p (") are shown as
# text ("< 0.0001"); integer columns as integers; other numbers with
# 4 significant digits.
stats_format_table <- function(df, integer_columns = character(0)) {
  if (!is.data.frame(df)) return(df)
  for (col in names(df)) {
    x <- df[[col]]
    if (!is.numeric(x)) next
    if (grepl("^p( |$|\\()", col)) {
      df[[col]] <- stats_format_p(x)
    } else if (col %in% integer_columns || is.integer(x) || is_whole_column(x)) {
      df[[col]] <- ifelse(is.na(x), NA_character_, as.character(round(x)))
    } else {
      df[[col]] <- stats_fmt(x)
    }
  }
  df
}


# Runs expr with a fixed seed and restores the user's random
# stream afterwards (reproducible permutation p-values).
stats_with_seed <- function(seed, expr) {
  env <- globalenv()
  had_seed <- exists(".Random.seed", envir = env, inherits = FALSE)
  if (had_seed) old_seed <- get(".Random.seed", envir = env)
  on.exit({
    if (had_seed) {
      assign(".Random.seed", old_seed, envir = env)
    } else if (exists(".Random.seed", envir = env, inherits = FALSE)) {
      rm(".Random.seed", envir = env)
    }
  })
  set.seed(seed)
  expr
}


# Every distinct allocation of units to groups of sizes n_g (one row
# per allocation, group code of each unit).
stats_all_allocations <- function(n_g) {
  n <- sum(n_g)
  rec <- function(free, sizes, g) {
    if (length(sizes) == 1) {
      out <- matrix(0L, 1, n)
      out[1, free] <- g
      return(out)
    }
    idx <- utils::combn(length(free), sizes[1])
    do.call(rbind, lapply(seq_len(ncol(idx)), function(j) {
      sub <- rec(free[-idx[, j]], sizes[-1], g + 1L)
      sub[, free[idx[, j]]] <- g
      sub
    }))
  }
  rec(seq_len(n), n_g, 1L)
}


# Tank-level permutation test (robustness check): whole tanks are
# exchanged between conditions, individuals stay in their tank.
# Statistic: one-way ANOVA F on the tank means (global test) and
# absolute difference of tank means (pairwise comparisons).
stats_tank_permutation <- function(d, g1, g2, unit = "tanks") {

  tm <- d |>
    group_by(Condition, Tank) |>
    summarise(y = mean(y), .groups = "drop") |>
    as.data.frame()
  tm$Condition <- droplevels(tm$Condition)
  levs <- levels(tm$Condition)
  k <- length(levs)
  n_t <- nrow(tm)
  codes <- as.integer(tm$Condition)
  n_g <- tabulate(codes, nbins = k)
  y <- tm$y

  f_stat <- function(cd) {
    m_g <- as.numeric(rowsum(y, cd, reorder = TRUE)) / n_g
    ssb <- sum(n_g * (m_g - mean(y))^2)
    ssw <- sum((y - m_g[cd])^2)
    if (ssw <= 0) return(Inf)
    (ssb / (k - 1)) / (ssw / (n_t - k))
  }

  f_obs <- f_stat(codes)
  # Exact test when the number of distinct allocations of the units to
  # the conditions is small (e.g., 1 680 for 3 conditions x 3 tanks):
  # every allocation is enumerated; Monte Carlo permutations otherwise.
  n_alloc_global <- exp(lfactorial(n_t) - sum(lfactorial(n_g)))
  if (n_alloc_global <= STATS_MAX_EXACT) {
    allocs <- stats_all_allocations(n_g)
    f_all <- apply(allocs, 1, f_stat)
    p_global <- mean(f_all >= f_obs * (1 - 1e-10))
    p_min_global <- 1 / nrow(allocs)
    method_global <- "exact"
  } else {
    f_perm <- stats_with_seed(
      STATS_PERMUTATION_SEED,
      vapply(
        seq_len(STATS_N_PERMUTATIONS),
        function(i) f_stat(codes[sample.int(n_t)]),
        numeric(1)
      )
    )
    p_global <- (sum(f_perm >= f_obs * (1 - 1e-10)) + 1) / (STATS_N_PERMUTATIONS + 1)
    p_min_global <- 1 / (STATS_N_PERMUTATIONS + 1)
    method_global <- "Monte Carlo"
  }

  pairwise <- do.call(rbind, lapply(seq_along(g1), function(j) {
    y1 <- y[tm$Condition == g1[j]]
    y2 <- y[tm$Condition == g2[j]]
    pool <- c(y1, y2)
    n1 <- length(y1)
    n_all <- length(pool)
    d_obs <- abs(mean(y2) - mean(y1))
    tol <- 1e-10 * max(1, d_obs)
    stat <- function(ix) abs(mean(pool[-ix]) - mean(pool[ix]))
    n_alloc <- choose(n_all, n1)

    if (n_alloc <= STATS_MAX_EXACT) {
      s_all <- utils::combn(n_all, n1, FUN = stat)
      p <- mean(s_all >= d_obs - tol)
      p_min <- mean(s_all >= max(s_all) - tol)
      method <- "exact"
    } else {
      s_perm <- stats_with_seed(
        STATS_PERMUTATION_SEED,
        vapply(
          seq_len(STATS_N_PERMUTATIONS),
          function(i) stat(sample.int(n_all, n1)),
          numeric(1)
        )
      )
      p <- (sum(s_perm >= d_obs - tol) + 1) / (STATS_N_PERMUTATIONS + 1)
      p_min <- 1 / (STATS_N_PERMUTATIONS + 1)
      method <- "Monte Carlo"
    }
    data.frame(
      Comparison = paste(g2[j], "vs", g1[j]),
      `Units compared` = paste0(length(y2), " vs ", n1),
      `Possible allocations` = n_alloc,
      Method = method,
      `p value` = p,
      `p minimum possible` = p_min,
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
  }))
  pairwise$`p adjusted` <- stats::p.adjust(pairwise$`p value`, method = "holm")

  list(
    global = data.frame(
      Test = paste0(
        if (unit == "tanks") "Tank permutation test (F on tank means, " else "Permutation test of individuals (F, ",
        if (method_global == "exact") {
          paste0("all ", format(round(n_alloc_global), big.mark = " "), " allocations)")
        } else {
          paste0(format(STATS_N_PERMUTATIONS, big.mark = " "), " random permutations)")
        }
      ),
      `N units` = n_t,
      `Possible allocations` = round(n_alloc_global),
      Method = method_global,
      F = f_obs,
      `p value` = p_global,
      `p minimum possible` = p_min_global,
      check.names = FALSE,
      stringsAsFactors = FALSE
    ),
    pairwise = pairwise
  )
}




# Condition-level design: tanks and biological replicates per
# condition, and for each variable the number of values.
stats_design_summary <- function(data, variables, has_tank = TRUE) {
  conditions <- levels(data$Condition)

  out <- data.frame(Condition = conditions, stringsAsFactors = FALSE)
  if (has_tank) {
    out$`N tanks` <- as.integer(tapply(data$Tank, data$Condition, function(x) length(unique(x)))[conditions])
  }
  out$`N biological replicates` <- as.integer(table(data$Condition)[conditions])
  if (has_tank) {
    out$`Individuals per tank` <- vapply(
      conditions,
      function(cn) {
        n <- table(data$Tank[data$Condition == cn])
        if (min(n) == max(n)) as.character(min(n)) else paste0(min(n), " - ", max(n))
      },
      character(1)
    )
  }

  for (v in variables) {
    has_value <- !is.na(data[[v]])
    col <- paste0(stats_biomarker_label(v), " (N values)")
    out[[col]] <- vapply(
      conditions,
      function(cn) sum(data$Condition == cn & has_value),
      integer(1)
    )
  }
  rownames(out) <- NULL
  out
}


stats_tank_summary <- function(data) {
  data |>
    group_by(Condition, Tank) |>
    summarise(
      `N biological replicates` = n(),
      Samples = paste(Sample, collapse = ", "),
      .groups = "drop"
    ) |>
    mutate(Condition = as.character(Condition)) |>
    as.data.frame()
}


## Models (glmmTMB) --------------------------------------------------------

stats_family_object <- function(family) {
  if (family == "gamma") stats::Gamma(link = "log") else stats::gaussian()
}


# Fits Value ~ Condition (+ (1 | Tank)) with the given family.
# dispersion = "common" or "condition" (one dispersion parameter per
# condition). Returns NULL if the fit fails.
stats_fit_glmm <- function(d, family, use_tank, dispersion = "common", REML = FALSE) {
  form <- if (use_tank) Value ~ Condition + (1 | Tank) else Value ~ Condition
  disp <- if (dispersion == "condition") ~ Condition else ~ 1
  fit_once <- function(control) {
    suppressWarnings(glmmTMB::glmmTMB(
      form,
      data = d,
      family = stats_family_object(family),
      dispformula = disp,
      REML = REML && family == "gaussian",
      control = control
    ))
  }
  fit <- tryCatch(fit_once(glmmTMB::glmmTMBControl()), error = function(e) NULL)
  ok <- !is.null(fit) && isTRUE(fit$sdr$pdHess) && is.finite(stats::logLik(fit))
  if (!ok) {
    # second attempt with another optimizer
    fit2 <- tryCatch(
      fit_once(glmmTMB::glmmTMBControl(optimizer = stats::optim, optArgs = list(method = "BFGS"))),
      error = function(e) NULL
    )
    if (!is.null(fit2) && isTRUE(fit2$sdr$pdHess)) {
      fit <- fit2
      ok <- TRUE
    }
  }
  if (is.null(fit)) return(NULL)
  attr(fit, "converged") <- ok
  fit
}


# Randomized quantile residuals (Dunn & Smyth 1996): the observed
# value is converted into its probability under the fitted
# distribution (conditional on the tank), then into a normal
# quantile. If the model is adequate they follow a standard normal
# distribution, whatever the family (same idea as DHARMa, Hartig).
stats_quantile_residuals <- function(fit, d, family) {
  mu <- as.numeric(stats::fitted(fit))
  disp <- as.numeric(stats::predict(fit, type = "disp"))
  if (family == "gamma") {
    # glmmTMB: dispersion returned as the coefficient of variation
    shape <- 1 / disp^2
    u <- stats::pgamma(d$Value, shape = shape, rate = shape / mu)
  } else {
    u <- stats::pnorm(d$Value, mean = mu, sd = disp)
  }
  u <- pmin(pmax(u, 1e-10), 1 - 1e-10)
  stats::qnorm(u)
}


stats_skewness <- function(x) {
  x <- x[is.finite(x)]
  n <- length(x)
  if (n < 3 || stats::sd(x) == 0) return(NA_real_)
  m <- mean(x)
  s <- stats::sd(x)
  n / ((n - 1) * (n - 2)) * sum(((x - m) / s)^3)
}


stats_prepare_response <- function(data, variable) {
  d <- data.frame(
    Row_ID = data$Row_ID,
    Sample = data$Sample,
    Condition = data$Condition,
    Tank = data$Tank,
    Value = data[[variable]],
    stringsAsFactors = FALSE
  )
  d <- d[!is.na(d$Value), , drop = FALSE]
  d$Condition <- droplevels(d$Condition)
  d$Tank <- factor(d$Tank, levels = unique(d$Tank))
  d
}


# Tab 02: fit both candidate distributions with the SAME design
# structure (ML, so that AIC values are comparable) and summarize
# their fit. No treatment p-value is computed here.
stats_model_choice <- function(data, variable, use_tank) {
  d <- stats_prepare_response(data, variable)
  if (nlevels(d$Condition) < 2) stop("At least two groups with values are required.")
  use_tank <- use_tank && any(table(d$Tank) > 1)

  out <- lapply(c("gaussian", "gamma"), function(fam) {
    fit <- stats_fit_glmm(d, fam, use_tank)
    if (is.null(fit)) {
      return(list(family = fam, ok = FALSE))
    }
    r <- stats_quantile_residuals(fit, d, fam)
    ks_p <- suppressWarnings(stats::ks.test(r, "pnorm")$p.value)
    list(
      family = fam,
      ok = TRUE,
      converged = attr(fit, "converged"),
      aic = stats::AIC(fit),
      resid = data.frame(
        Row_ID = d$Row_ID, Sample = d$Sample, Condition = d$Condition,
        Value = d$Value, Fitted = as.numeric(stats::fitted(fit)), Residual = r
      ),
      skew = stats_skewness(r),
      ks_p = ks_p,
      n_extreme = sum(abs(r) > STATS_EXTREME_RESIDUAL)
    )
  })
  names(out) <- c("gaussian", "gamma")

  aics <- vapply(out, function(o) if (isTRUE(o$ok)) o$aic else NA_real_, numeric(1))
  best_aic <- suppressWarnings(min(aics, na.rm = TRUE))

  table <- do.call(rbind, lapply(out, function(o) {
    misfit <- if (!isTRUE(o$ok)) NA else {
      !isTRUE(o$converged) || abs(o$skew) > STATS_MISFIT_SKEW || o$ks_p < STATS_MISFIT_KS_P
    }
    data.frame(
      Distribution = STATS_FAMILY_LABELS[[o$family]],
      AIC = if (isTRUE(o$ok)) o$aic else NA_real_,
      `Delta AIC` = if (isTRUE(o$ok)) o$aic - best_aic else NA_real_,
      Converged = if (isTRUE(o$ok)) ifelse(o$converged, "Yes", "No") else "Failed",
      `Residual skewness` = if (isTRUE(o$ok)) o$skew else NA_real_,
      `p (KS, residuals vs normal)` = if (isTRUE(o$ok)) o$ks_p else NA_real_,
      "N residuals beyond \u00b1 2.5" = if (isTRUE(o$ok)) o$n_extreme else NA_integer_,
      `Clear misfit` = ifelse(is.na(misfit), "Fit failed", ifelse(misfit, "Yes", "No")),
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
  }))
  rownames(table) <- NULL

  misfit <- setNames(table$`Clear misfit`, c("gaussian", "gamma"))
  suggestion <- if (misfit[["gamma"]] %in% c("Yes", "Fit failed") && misfit[["gaussian"]] == "No") {
    list(
      family = "gaussian",
      text = paste0(
        "The Gamma model (default) clearly does not fit these data, whereas ",
        "the Gaussian model does. Check this on the plots below: if confirmed, ",
        "select the Gaussian model and write the reason in the justification ",
        "box (e.g., 'Gamma: strongly asymmetric residuals on the Q-Q plot')."
      )
    )
  } else if (misfit[["gamma"]] == "Yes" && misfit[["gaussian"]] == "Yes") {
    list(
      family = "gamma",
      text = paste0(
        "Neither model fits perfectly, often because of a few unusual values. ",
        "Keep the default Gamma model, check the potential outliers in tab 03. Comparison of groups ",
        "(remove them only for a biological or technical reason), and look at ",
        "the permutation test, which does not depend on the distribution."
      )
    )
  } else {
    list(
      family = "gamma",
      text = paste0(
        "The Gamma model (default) fits these data adequately: keep it.",
        if (!is.na(aics[["gaussian"]]) && aics[["gaussian"]] < aics[["gamma"]] - 2) {
          paste0(
            " The Gaussian model has a lower AIC, i.e., it fits these ",
            "particular values slightly better, but this is not a reason to ",
            "switch: the Gamma model is adequate, and keeping the same model ",
            "for this variable in every study keeps the results ",
            "comparable."
          )
        } else {
          ""
        }
      )
    )
  }

  list(
    variable = variable,
    label = stats_biomarker_label(variable),
    use_tank = use_tank,
    table = table,
    fits = out,
    suggestion = suggestion
  )
}


# Wald test of a set of linear combinations L %*% beta
stats_wald_F <- function(L, beta, V, df2) {
  est <- L %*% beta
  W <- as.numeric(t(est) %*% solve(L %*% V %*% t(L)) %*% est)
  q <- nrow(L)
  F <- W / q
  list(F = F, df1 = q, df2 = df2, p = stats::pf(F, q, df2, lower.tail = FALSE))
}


# Main analysis of one variable (tab 03).
stats_analyse_variable <- function(
    data,
    variable,
    family = STATS_DEFAULT_FAMILY,
    alpha = STATS_DEFAULT_ALPHA,
    comparisons = "reference",
    reference = NULL,
    robustness = FALSE,
    ignore_tank = FALSE,
    variance_model = "common",
    has_tank = TRUE
) {

  if (!variable %in% names(data)) {
    stop("Unknown variable column: ", variable)
  }

  d <- stats_prepare_response(data, variable)
  levs <- levels(d$Condition)
  k <- length(levs)
  notes <- character(0)

  if (k < 2) {
    stop("At least two groups with values are required to compare groups.")
  }

  n_i <- vapply(levs, function(l) sum(d$Condition == l), integer(1))
  tanks_i <- vapply(levs, function(l) length(unique(d$Tank[d$Condition == l])), integer(1))
  several_per_tank <- has_tank && any(table(d$Tank) > 1)
  use_tank <- several_per_tank && !ignore_tank

  if (use_tank && any(tanks_i < 2)) {
    stop(
      "Each group needs at least 2 tanks with values for this variable. ",
      "Group(s) with fewer than 2 tanks: ",
      paste(levs[tanks_i < 2], collapse = ", "), "."
    )
  }
  if (!use_tank && any(n_i < 2)) {
    stop(
      "Each group needs at least 2 values for this variable. ",
      "Group(s) with fewer than 2 values: ",
      paste(levs[n_i < 2], collapse = ", "), "."
    )
  }

  not_analysed <- setdiff(levels(data$Condition), levs)
  if (length(not_analysed) > 0) {
    notes <- c(notes, paste0(
      "Group(s) without any value for this variable (not analyzed): ",
      paste(not_analysed, collapse = ", "), "."
    ))
  }
  if (use_tank && any(tanks_i < 3)) {
    notes <- c(notes, paste0(
      "Only 2 tanks for: ", paste(levs[tanks_i < 3], collapse = ", "),
      ". The statistical power is very low (at least 4-5 tanks per ",
      "group are recommended)."
    ))
  }
  if (ignore_tank && several_per_tank) {
    notes <- c(notes, paste0(
      "Tank effect IGNORED: individuals are treated as independent ",
      "experimental units. p-values may be too low (pseudoreplication): justify ",
      "this choice in the Methods."
    ))
  }

  if (is.null(reference) || !reference %in% levs) {
    reference <- levs[1]
  }

  n_total <- nrow(d)
  n_units <- if (use_tank) sum(tanks_i) else n_total
  df2 <- n_units - k
  if (df2 < 1) stop("Not enough experimental units to estimate the variability (degrees of freedom < 1).")
  df_text <- if (use_tank) "(Ntanks - Nconditions)" else "(Nindividuals - Nconditions)"

  ### Model ---------------------------------------------------------------
  fit <- stats_fit_glmm(d, family, use_tank, dispersion = variance_model, REML = TRUE)
  if (is.null(fit)) {
    stop("The model could not be fitted for this variable.")
  }
  if (!isTRUE(attr(fit, "converged"))) {
    notes <- c(notes, paste0(
      "Convergence problem of the model (often a tank variance close to ",
      "zero with few tanks): check the results, and consider the ",
      "permutation test as a robustness check."
    ))
  }

  if (use_tank) {
    tank_sd <- tryCatch(sqrt(as.numeric(glmmTMB::VarCorr(fit)$cond$Tank[1])), error = function(e) NA_real_)
    if (!is.na(tank_sd) && tank_sd < STATS_SINGULAR_SD) {
      notes <- c(notes, paste0(
        "Singular fit: the variance between tanks is estimated at (almost) zero. ",
        "This is frequent with few tanks; the group effect is still tested with ",
        "the degrees of freedom of the tanks (conservative). The permutation test can ",
        "be used as a robustness check."
      ))
    }
  }

  beta <- glmmTMB::fixef(fit)$cond
  V <- as.matrix(stats::vcov(fit)$cond)

  M <- cbind(1, rbind(0, diag(k - 1)))
  if (k == 2) M <- cbind(1, c(0, 1))
  rownames(M) <- levs

  # Global test
  global_test <- stats_wald_F(M[-1, , drop = FALSE] - M[rep(1, k - 1), , drop = FALSE], beta, V, df2)

  # Condition estimates (link scale -> response scale)
  eta <- as.numeric(M %*% beta)
  eta_se <- sqrt(diag(M %*% V %*% t(M)))
  t_crit <- stats::qt(1 - alpha / 2, df2)
  inv <- if (family == "gamma") exp else identity
  est_mean <- inv(eta)
  est_lower <- inv(eta - t_crit * eta_se)
  est_upper <- inv(eta + t_crit * eta_se)

  ci_level <- paste0(round((1 - alpha) * 100, 1), " %")
  model_label <- paste0(
    if (use_tank) "GLMM " else "GLM ",
    STATS_FAMILY_LABELS[[family]],
    if (use_tank) ", Tank as random effect" else "",
    if (variance_model == "condition") ", one dispersion per group" else ""
  )

  ### Effect sizes: R² and ICC (Nakagawa et al. 2017) ---------------------
  var_fixed <- stats::var(as.numeric(stats::model.matrix(~ Condition, d) %*% beta))
  var_tank <- if (use_tank) as.numeric(glmmTMB::VarCorr(fit)$cond$Tank[1, 1]) else 0
  disp <- as.numeric(stats::predict(fit, type = "disp"))
  var_dist <- if (family == "gamma") {
    # log link: distribution-specific variance on the latent scale
    mean(trigamma(1 / disp^2))
  } else {
    mean(disp^2)
  }
  var_all <- var_fixed + var_tank + var_dist
  r2_marginal <- var_fixed / var_all
  r2_conditional <- if (use_tank) (var_fixed + var_tank) / var_all else NA_real_
  icc <- if (use_tank) var_tank / (var_tank + var_dist) else NA_real_

  ### Descriptive statistics + model estimates ----------------------------
  descriptive <- d |>
    group_by(Condition) |>
    summarise(
      `N tanks` = n_distinct(Tank),
      `N biological replicates` = n(),
      Mean = mean(Value),
      SD = sd(Value),
      `CV (%)` = 100 * sd(Value) / mean(Value),
      Median = median(Value),
      Min = min(Value),
      Max = max(Value),
      .groups = "drop"
    ) |>
    mutate(Condition = as.character(Condition)) |>
    as.data.frame()
  if (!has_tank) descriptive$`N tanks` <- NULL
  descriptive[["Mean (model)"]] <- est_mean
  descriptive[[paste0("Lower CI ", ci_level)]] <- est_lower
  descriptive[[paste0("Upper CI ", ci_level)]] <- est_upper

  ### Global test table ---------------------------------------------------
  global <- data.frame(
    Model = model_label,
    Test = "Wald F test",
    F = global_test$F,
    `df (numerator)` = global_test$df1,
    `df (denominator)` = df2,
    `p value` = global_test$p,
    "R\u00b2 marginal (Group)" = r2_marginal,
    "R\u00b2 conditional (Group + Tank)" = r2_conditional,
    `Tank share of variance (ICC)` = icc,
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  if (!use_tank) {
    global[["R\u00b2 conditional (Group + Tank)"]] <- NULL
    global$`Tank share of variance (ICC)` <- NULL
  }
  global$Significance <- stats_stars(global$`p value`, alpha)
  global$`Significant difference` <- ifelse(global$`p value` < alpha, "Yes", "No")

  ### Comparisons ---------------------------------------------------------
  if (comparisons == "all") {
    pairs <- utils::combn(levs, 2)
    g1 <- pairs[1, ]
    g2 <- pairs[2, ]
  } else {
    g2 <- setdiff(levs, reference)
    g1 <- rep(reference, length(g2))
  }
  n_comp <- length(g1)

  L <- M[g2, , drop = FALSE] - M[g1, , drop = FALSE]
  delta <- as.numeric(L %*% beta)
  se <- sqrt(diag(L %*% V %*% t(L)))
  t_val <- delta / se
  p_raw <- 2 * stats::pt(-abs(t_val), df2)

  if (comparisons == "all" && k > 2) {
    p_adj <- stats::ptukey(abs(t_val) * sqrt(2), k, df2, lower.tail = FALSE)
    crit <- stats::qtukey(1 - alpha, k, df2) / sqrt(2)
    comparison_method <- paste0(
      "All pairwise comparisons, Tukey adjustment (simultaneous ", ci_level,
      " CIs), ", df2, " degrees of freedom ", df_text, ", two-sided."
    )
  } else {
    p_adj <- stats::p.adjust(p_raw, method = "holm")
    crit <- stats::qt(1 - alpha / (2 * n_comp), df2)
    comparison_method <- if (n_comp == 1) {
      paste0("Single comparison (no adjustment needed), ", ci_level, " CI, ",
             df2, " degrees of freedom ", df_text, ", two-sided.")
    } else {
      paste0("Each group vs '", reference, "', Holm adjustment ",
             "(Bonferroni simultaneous ", ci_level, " CIs), ", df2,
             " degrees of freedom ", df_text, ", two-sided.")
    }
  }

  pairwise <- data.frame(
    Group_1 = g1,
    Group_2 = g2,
    Comparison = paste(g2, "vs", g1),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  if (family == "gamma") {
    # log link: the difference on the link scale is the log of the
    # ratio of the means
    ratio <- exp(delta)
    pairwise$`Change (%)` <- 100 * (ratio - 1)
    pairwise$`Lower CI (%)` <- 100 * (exp(delta - crit * se) - 1)
    pairwise$`Upper CI (%)` <- 100 * (exp(delta + crit * se) - 1)
    pairwise$`Ratio of means` <- ratio
  } else {
    # identity link: difference of means; % change by the delta method
    m1 <- as.numeric(M[g1, , drop = FALSE] %*% beta)
    m2 <- as.numeric(M[g2, , drop = FALSE] %*% beta)
    r <- m2 / m1
    grad <- (M[g2, , drop = FALSE] - r * M[g1, , drop = FALSE]) / m1
    r_se <- sqrt(diag(grad %*% V %*% t(grad)))
    pairwise$`Change (%)` <- 100 * (r - 1)
    pairwise$`Lower CI (%)` <- 100 * (r - crit * r_se - 1)
    pairwise$`Upper CI (%)` <- 100 * (r + crit * r_se - 1)
    pairwise$`Difference of means` <- delta
    pairwise$`Diff. Lower CI` <- delta - crit * se
    pairwise$`Diff. Upper CI` <- delta + crit * se
  }
  pairwise$t <- t_val
  pairwise$df <- df2
  pairwise$`p value` <- p_raw
  pairwise$`p adjusted` <- p_adj
  pairwise$Significance <- stats_stars(p_adj, alpha)
  pairwise$`Significant difference` <- ifelse(p_adj < alpha, "Yes", "No")

  ### Potential outliers --------------------------------------------------
  resid <- data.frame(
    Row_ID = d$Row_ID,
    Sample = d$Sample,
    Condition = d$Condition,
    Tank = as.character(d$Tank),
    Value = d$Value,
    Fitted = as.numeric(stats::fitted(fit)),
    Residual = stats_quantile_residuals(fit, d, family)
  )
  resid$Extreme <- abs(resid$Residual) > STATS_EXTREME_RESIDUAL

  ### Robustness check (optional) -----------------------------------------
  permutation <- NULL
  if (robustness) {
    d_perm <- d
    d_perm$y <- d$Value
    if (!use_tank) d_perm$Tank <- factor(d$Row_ID)
    permutation <- tryCatch(
      stats_tank_permutation(d_perm, g1, g2, unit = if (use_tank) "tanks" else "individuals"),
      error = function(e) NULL
    )
  }

  if (!is.null(permutation)) {
    p_perm <- permutation$global$`p value`
    if ((global_test$p < alpha) != (p_perm < alpha)) {
      notes <- c(notes, paste0(
        "The model (", stats_p_text(global_test$p), ") and the distribution-free ",
        "permutation test (", stats_p_text(p_perm), ") disagree on the ",
        "significance of the group effect. Wald tests of GLMMs can be ",
        "slightly liberal with few experimental units: report ",
        "both results and interpret this effect with caution."
      ))
    }
  }

  ### Inter-individual variability ----------------------------------------
  variability <- tryCatch(
    stats_variability(d, family, use_tank, levs, reference, alpha, comparisons),
    error = function(e) NULL
  )

  list(
    ok = TRUE,
    variable = variable,
    label = stats_biomarker_label(variable),
    family = family,
    alpha = alpha,
    reference = reference,
    comparisons = comparisons,
    has_tank = has_tank,
    use_tank = use_tank,
    ignore_tank = ignore_tank,
    variance_model = variance_model,
    data = d,
    levels = levs,
    k = k,
    n_i = n_i,
    tanks_i = tanks_i,
    n_total = n_total,
    n_units = n_units,
    df2 = df2,
    model_label = model_label,
    converged = isTRUE(attr(fit, "converged")),
    condition_estimates = data.frame(
      Condition = levs, estimate = est_mean, lower = est_lower, upper = est_upper,
      stringsAsFactors = FALSE
    ),
    descriptive = descriptive,
    global = global,
    r2_marginal = r2_marginal,
    icc = icc,
    comparison_method = comparison_method,
    pairwise = pairwise,
    residuals = resid,
    permutation = permutation,
    variability = variability,
    notes = notes
  )
}


stats_analyse_safely <- function(...) {
  tryCatch(
    stats_analyse_variable(...),
    error = function(e) list(ok = FALSE, message = conditionMessage(e))
  )
}


## Inter-individual variability --------------------------------------------

# Szabó et al. (2021): a change of variability between individuals
# can be an early sign of disturbance, even without a change of the
# mean. The model of tab 03 is refitted with one dispersion
# parameter per condition and compared with the common-dispersion
# model (likelihood ratio test, ML). With the Gamma family the
# dispersion is the coefficient of variation, i.e., variability
# relative to the mean (the increase of the SD with the mean is
# already accounted for); with the Gaussian family it is the SD.
# With tanks, it is the variability between individuals WITHIN
# tanks (tank-to-tank differences are in the random effect).
# comparisons: "reference" (each condition vs the reference group) or
# "all" (all pairs), as for the comparison of the means (tab 03);
# Holm-adjusted p-values and Bonferroni simultaneous CIs in both cases.
stats_variability <- function(d, family, use_tank, levs, reference, alpha,
                              comparisons = "reference") {

  notes <- character(0)
  measure <- if (family == "gamma") "CV" else "SD"

  table_cond <- do.call(rbind, lapply(levs, function(l) {
    x <- d$Value[d$Condition == l]
    tk <- as.character(d$Tank[d$Condition == l])
    data.frame(
      Condition = l,
      `N biological replicates` = length(x),
      `Observed SD` = stats::sd(x),
      `Observed CV (%)` = 100 * stats::sd(x) / mean(x),
      check_measure = measure,
      `df for the within-tank variability` = as.integer(if (use_tank) sum(table(tk) - 1) else length(x) - 1),
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
  }))
  if (!use_tank) {
    names(table_cond)[names(table_cond) == "df for the within-tank variability"] <- "df for the variability"
  }
  table_cond$check_measure <- NULL
  if (measure == "CV") table_cond$`Observed SD` <- NULL else table_cond$`Observed CV (%)` <- NULL

  m0 <- stats_fit_glmm(d, family, use_tank, dispersion = "common")
  m1 <- stats_fit_glmm(d, family, use_tank, dispersion = "condition")
  if (is.null(m0) || is.null(m1)) stop("Variability models could not be fitted.")

  lr <- as.numeric(2 * (stats::logLik(m1) - stats::logLik(m0)))
  df_lr <- length(levs) - 1
  p_lr <- stats::pchisq(max(lr, 0), df_lr, lower.tail = FALSE)

  # Dispersion of each condition (CV for Gamma, SD for Gaussian)
  nd <- data.frame(Condition = factor(levs, levels = levs))
  disp_pred <- as.numeric(stats::predict(m1, newdata = nd, type = "disp", re.form = NA, allow.new.levels = TRUE))
  names(disp_pred) <- levs
  col_model <- paste0(
    if (use_tank) "Within-tank " else "", measure, " (model)"
  )
  table_cond[[col_model]] <- if (measure == "CV") 100 * disp_pred else disp_pred
  if (measure == "CV") names(table_cond)[names(table_cond) == col_model] <- paste0(col_model, " (%)")

  global <- data.frame(
    Test = paste0(
      "Likelihood ratio test: one ", measure, " per group vs a common ",
      measure, " (", STATS_FAMILY_LABELS[[family]],
      if (use_tank) ", within tanks" else "", ")"
    ),
    "Chi\u00b2" = lr,
    df = df_lr,
    `p value` = p_lr,
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  global$Significance <- stats_stars(p_lr, alpha)
  global$`Significant difference` <- ifelse(p_lr < alpha, "Yes", "No")

  # Ratios vs reference from the dispersion coefficients. The scale
  # factor linking the dispersion coefficients to log(CV or SD) is
  # read from the fitted model, so it does not depend on internal
  # parameterisations.
  b <- glmmTMB::fixef(m1)$disp
  Vd <- as.matrix(stats::vcov(m1)$disp)
  Md <- cbind(1, rbind(0, diag(length(levs) - 1)))
  if (length(levs) == 2) Md <- cbind(1, c(0, 1))
  rownames(Md) <- levs
  lin <- as.numeric(Md %*% b)
  a <- if (length(levs) > 1 && abs(lin[2] - lin[1]) > 1e-12) {
    (log(disp_pred[2]) - log(disp_pred[1])) / (lin[2] - lin[1])
  } else {
    # glmmTMB: log(shape) for Gamma (CV = shape^-1/2), log(variance)
    # for Gaussian (SD = variance^1/2)
    if (family == "gamma") -0.5 else 0.5
  }
  # Confidence interval of the variability of each condition
  z1 <- stats::qnorm(1 - alpha / 2)
  se_cond <- vapply(levs, function(l) {
    Ll <- Md[l, , drop = FALSE]
    abs(a) * sqrt(as.numeric(Ll %*% Vd %*% t(Ll)))
  }, numeric(1))
  scale_out <- if (measure == "CV") 100 else 1
  per_condition <- data.frame(
    Condition = levs,
    estimate = scale_out * disp_pred,
    lower = scale_out * disp_pred * exp(-z1 * se_cond),
    upper = scale_out * disp_pred * exp(z1 * se_cond),
    stringsAsFactors = FALSE
  )
  ci_lab <- paste0(round((1 - alpha) * 100, 1), " %")
  table_cond[[paste0("Lower CI ", ci_lab)]] <- per_condition$lower
  table_cond[[paste0("Upper CI ", ci_lab)]] <- per_condition$upper

  # Pairs compared: the same as for the means (tab 03)
  if (comparisons == "all") {
    pairs <- utils::combn(levs, 2)
    g1 <- pairs[1, ]
    g2 <- pairs[2, ]
  } else {
    g2 <- setdiff(levs, reference)
    g1 <- rep(reference, length(g2))
  }
  z <- stats::qnorm(1 - alpha / (2 * length(g1)))
  ratios <- do.call(rbind, lapply(seq_along(g1), function(i) {
    Lr <- Md[g2[i], , drop = FALSE] - Md[g1[i], , drop = FALSE]
    est <- a * as.numeric(Lr %*% b)
    se <- abs(a) * sqrt(as.numeric(Lr %*% Vd %*% t(Lr)))
    data.frame(
      Group_1 = g1[i],
      Group_2 = g2[i],
      Comparison = paste(g2[i], "vs", g1[i]),
      Ratio = exp(est),
      `Lower CI` = exp(est - z * se),
      `Upper CI` = exp(est + z * se),
      `p value` = 2 * stats::pnorm(-abs(est / se)),
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
  }))
  names(ratios)[names(ratios) == "Ratio"] <- paste0(measure, " ratio")
  ratios$`p adjusted` <- stats::p.adjust(ratios$`p value`, method = "holm")
  ratios$Significance <- stats_stars(ratios$`p adjusted`, alpha)
  ratios$Change <- ifelse(
    ratios$`p adjusted` < alpha,
    ifelse(ratios[[paste0(measure, " ratio")]] > 1, "Increase", "Decrease"),
    "No significant change"
  )

  df_col <- names(table_cond)[grepl("^df for", names(table_cond))]
  low_df <- table_cond$Condition[table_cond[[df_col]] < 4]
  if (length(low_df) > 0) {
    notes <- c(notes, paste0(
      "The variability of ", paste(low_df, collapse = ", "), " is estimated ",
      "from fewer than 4 degrees of freedom",
      if (use_tank) " (too few individuals per tank)" else "",
      ": the estimate is unstable and may create artifactual differences."
    ))
  }
  if (family == "gaussian") {
    notes <- c(notes, paste0(
      "Gaussian model: the SD is compared. For positive variables the SD ",
      "often increases with the mean, so a change in SD may only reflect ",
      "a change in the mean (the Gamma model compares CVs instead)."
    ))
  }

  list(
    measure = measure,
    table = table_cond,
    global = global,
    ratios = ratios,
    per_condition = per_condition,
    reference = reference,
    comparisons = comparisons,
    method = paste0(
      if (comparisons == "all") paste0("All pairwise ", measure, " ratios")
      else paste0(measure, " ratios of each group vs '", reference, "'"),
      " from the model with one dispersion per group (Wald), Bonferroni simultaneous ",
      round((1 - alpha) * 100, 1), " % CIs, Holm-adjusted p-values",
      if (nrow(ratios) == 1) " (single comparison: no adjustment)" else "", "."
    ),
    notes = notes
  )
}


## Summaries ---------------------------------------------------------------

stats_significant_pairs_text <- function(res) {
  sig <- res$pairwise[res$pairwise$`Significant difference` == "Yes", , drop = FALSE]
  if (nrow(sig) == 0) return("None")
  paste0(
    sig$Comparison, " (", ifelse(sig$`Change (%)` > 0, "+", ""),
    stats_fmt(sig$`Change (%)`), " %)",
    collapse = "; "
  )
}


stats_variability_text <- function(res) {
  v <- res$variability
  if (is.null(v)) return(NA_character_)
  ch <- v$ratios[v$ratios$Change != "No significant change", , drop = FALSE]
  if (nrow(ch) == 0) return("None")
  paste0(ch$Comparison, " (", v$measure, " x", stats_fmt(ch[[paste0(v$measure, " ratio")]]), ")",
         collapse = "; ")
}


stats_summary_row <- function(res, variable) {
  empty <- data.frame(
    `Variable` = stats_biomarker_label(variable),
    Model = NA_character_,
    `N biological replicates` = NA_integer_,
    `N experimental units` = NA_integer_,
    F = NA_real_,
    `df (numerator)` = NA_integer_,
    `df (denominator)` = NA_integer_,
    `p value` = NA_real_,
    "R\u00b2 marginal (Group)" = NA_real_,
    `Significant comparisons` = NA_character_,
    `p (permutation)` = NA_real_,
    `p variability` = NA_real_,
    `Variability changes` = NA_character_,
    Note = NA_character_,
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  if (!isTRUE(res$ok)) {
    empty$Note <- res$message
    return(empty)
  }
  data.frame(
    `Variable` = res$label,
    Model = res$model_label,
    `N biological replicates` = res$n_total,
    `N experimental units` = res$n_units,
    F = res$global$F,
    `df (numerator)` = res$global$`df (numerator)`,
    `df (denominator)` = res$global$`df (denominator)`,
    `p value` = res$global$`p value`,
    "R\u00b2 marginal (Group)" = res$r2_marginal,
    `Significant comparisons` = stats_significant_pairs_text(res),
    `p (permutation)` = if (is.null(res$permutation)) NA_real_ else res$permutation$global$`p value`,
    `p variability` = if (is.null(res$variability)) NA_real_ else res$variability$global$`p value`,
    `Variability changes` = stats_variability_text(res),
    Note = paste(res$notes, collapse = " "),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
}


# Individuals flagged as potential outliers for several responses
stats_individual_profile <- function(results, has_tank = TRUE) {
  flags <- do.call(rbind, lapply(results, function(res) {
    if (!isTRUE(res$ok)) return(NULL)
    r <- res$residuals[res$residuals$Extreme, , drop = FALSE]
    if (nrow(r) == 0) return(NULL)
    data.frame(
      Sample = r$Sample,
      Condition = as.character(r$Condition),
      Tank = r$Tank,
      `Variable` = res$label,
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
  }))
  if (is.null(flags) || nrow(flags) == 0) {
    return(data.frame(
      Sample = character(0), Condition = character(0),
      `N variables flagged` = integer(0), `Variables` = character(0),
      check.names = FALSE
    ))
  }
  out <- flags |>
    group_by(Sample, Condition, Tank) |>
    summarise(
      `N variables flagged` = n(),
      `Variables` = paste(`Variable`, collapse = ", "),
      .groups = "drop"
    ) |>
    arrange(desc(`N variables flagged`)) |>
    as.data.frame()
  if (!has_tank) out$Tank <- NULL
  out
}


## Plots -------------------------------------------------------------------

# X axis with the names of the conditions (size PLOT_TEXT["names"]).
# With more than 5 conditions the names are vertical; otherwise their
# size is reduced only when they would overlap (narrow panels), so that
# no name is dropped.
condition_axis <- function(levs, lwd = 2, cex = PLOT_TEXT[["names"]], col = "#000000") {
  k <- length(levs)
  if (k > 5) {
    axis(1, at = seq_len(k), labels = levs, las = 2, lwd = lwd, cex.axis = cex, col.axis = col)
    return(invisible(NULL))
  }
  w <- max(graphics::strwidth(levs, cex = cex))
  if (w > 0.92) cex <- cex * 0.92 / w
  axis(1, at = seq_len(k), labels = levs, las = 1, lwd = lwd, cex.axis = cex, gap.axis = 0, col.axis = col)
  invisible(NULL)
}


# Graph of tab 03. Two types:
#   type = "dots": mean of each group estimated by the model and its
#                  confidence interval; individual values optional.
#   type = "box" : boxplots of the individual values; individual values
#                  optional.
# Significant differences: letters (all pairs, more than 2 groups), stars
# (each group vs the reference) or bracket (2 groups); optionally only
# when the global test is significant. Drawn by group_graph_draw() with
# the appearance of the graph editor ('style').
stats_graph_spec <- function(res, show_brackets = TRUE, protected = FALSE, letter_order = "mean") {
  show <- isTRUE(show_brackets) && !(isTRUE(protected) && !isTRUE(res$global$`p value` < res$alpha))
  est <- res$condition_estimates
  ann <- if (isTRUE(show_brackets)) {
    group_graph_annotation(res$levels, res$pairwise, res$comparisons, res$reference, show = show,
                           means = stats::setNames(est$estimate, est$Condition),
                           letter_order = letter_order)
  } else {
    list(type = "none")
  }
  est <- res$condition_estimates
  group_graph_spec(
    data = res$data,
    estimates = data.frame(estimate = est$estimate, lower = est$lower, upper = est$upper),
    annotation = ann,
    title = res$label,
    subtitle = paste0(
      res$model_label, ": ",
      stats_F_text(res$global$F, res$global$`df (numerator)`, res$global$`df (denominator)`),
      ", ", stats_p_text(res$global$`p value`), " (", res$global$Significance, ")"
    ),
    y_label = if (!is.null(res$unit)) res$unit else res$label,
    x_label = "Group",
    estimate_label = "model estimate"
  )
}

stats_plot_boxplot <- function(
    res,
    y_label = NULL,
    show_points = TRUE,
    show_brackets = TRUE,
    type = "dots",
    protected = FALSE,
    letter_order = "mean",
    colours = NULL,
    title = NULL,
    x_label = NULL,
    show_stats = TRUE,
    style = list(),
    show_x_title = TRUE,
    subtitle = NULL,
    ylim = NULL,
    limits_only = FALSE
) {
  st <- graph_style_complete(style)
  if (!is.null(colours)) st$colours <- colours
  group_graph_draw(
    stats_graph_spec(res, show_brackets, protected, letter_order),
    type = if (identical(type, "box")) "box" else "mean_ci",
    show_points = show_points, style = st,
    title = title, subtitle = subtitle, x_label = x_label, y_label = y_label,
    show_subtitle = graph_show_stats(show_stats), show_x_title = show_x_title,
    ylim = ylim, limits_only = limits_only
  )
}


# Tab 02 diagnostics: one row per candidate distribution.
#   left  : normal Q-Q plot of the randomized quantile residuals
#   middle: residuals per condition (spread)
#   right : observed values vs values predicted by the model
stats_plot_model_choice <- function(choice, colours = NULL, title = NULL) {
  fits <- Filter(function(o) isTRUE(o$ok), choice$fits)
  if (length(fits) == 0) return(invisible(NULL))
  levs <- levels(fits[[1]]$resid$Condition)
  k <- length(levs)
  st <- graph_style_complete(list(colours = colours, legend_title = "Group"))
  lim <- STATS_EXTREME_RESIDUAL
  th <- beatox_theme(st) + ggplot2::theme(plot.title = ggplot2::element_text(size = gg_text(1.5)))
  pts <- function(p) p + gg_group_scales(levs, st)

  panels <- list()
  for (o in fits) {
    rd <- o$resid
    rd$Condition <- factor(as.character(rd$Condition), levels = levs)
    fam <- if (o$family == "gamma") "Gamma model" else "Gaussian model"
    q <- stats::qqnorm(rd$Residual, plot.it = FALSE)
    rd$qx <- q$x
    rd$qy <- q$y
    rd$xj <- as.integer(rd$Condition) + stats_with_seed(1, stats::runif(nrow(rd), -0.13, 0.13))
    rng <- range(c(rd$Value, rd$Fitted), na.rm = TRUE)
    ext <- rd[abs(rd$Residual) > lim, , drop = FALSE]

    p1 <- pts(ggplot2::ggplot(rd, ggplot2::aes(qx, qy, fill = Condition, colour = Condition)) +
      ggplot2::geom_abline(intercept = 0, slope = 1, linewidth = gg_lw(3), colour = "#2c7fb8") +
      ggplot2::geom_point(shape = 21, size = gg_point(2.2), stroke = 1)) +
      ggplot2::labs(title = paste0(fam, "\nQ-Q plot"), x = "Expected (normal quantiles)", y = "Quantile residuals") +
      th + ggplot2::theme(legend.position = c(0.02, 0.98), legend.justification = c(0, 1))
    p2 <- pts(ggplot2::ggplot(rd, ggplot2::aes(xj, Residual, fill = Condition, colour = Condition)) +
      ggplot2::geom_hline(yintercept = 0, linetype = 2, colour = "#555555", linewidth = gg_lw(2.5)) +
      ggplot2::geom_hline(yintercept = c(-lim, lim), linetype = 3, colour = "#b00020", linewidth = gg_lw(2.5)) +
      ggplot2::geom_point(shape = 21, size = gg_point(2.2), stroke = 1) +
      ggplot2::geom_text(data = ext, ggplot2::aes(xj, Residual, label = Sample), hjust = -0.25, colour = "#b00020",
                         size = gg_geom_text(PLOT_TEXT[["note"]]), inherit.aes = FALSE)) +
      ggplot2::scale_x_continuous(breaks = seq_len(k), labels = levs, limits = c(0.5, k + 0.5)) +
      ggplot2::expand_limits(y = c(-lim - 0.5, lim + 0.5)) +
      ggplot2::labs(title = paste0(fam, "\nResiduals per group"), x = NULL, y = "Quantile residuals") +
      th + ggplot2::theme(legend.position = "none")
    p3 <- pts(ggplot2::ggplot(rd, ggplot2::aes(Fitted, Value, fill = Condition, colour = Condition)) +
      ggplot2::geom_abline(intercept = 0, slope = 1, linewidth = gg_lw(3), colour = "#2c7fb8") +
      ggplot2::geom_point(shape = 21, size = gg_point(2.2), stroke = 1)) +
      ggplot2::coord_cartesian(xlim = rng, ylim = rng) +
      ggplot2::labs(title = paste0(fam, "\nObserved vs predicted"), x = "Predicted by the model", y = "Observed") +
      th + ggplot2::theme(legend.position = "none")
    panels <- c(panels, list(p1, p2, p3))
  }
  # three graphs per distribution (patchwork): no tooltip
  fig <- patchwork::wrap_plots(panels, ncol = 3, byrow = TRUE)
  if (!is.null(title)) {
    fig <- fig + patchwork::plot_annotation(
      title = title,
      theme = ggplot2::theme(plot.title = ggplot2::element_text(size = gg_text(2.2), face = "bold", hjust = 0.5))
    )
  }
  beatox_plot(fig, NULL)
}


# Tab 04, default graph: variability (CV or SD) of each condition
# estimated by the model, with its confidence interval. Comparisons vs
# the reference group: dashed line = variability of the reference group,
# star = condition different from it. All pairs: significance brackets,
# as in the graph of tab 03.
stats_plot_variability_conditions <- function(res, colours = NULL) {
  v <- res$variability
  if (is.null(v) || is.null(v$per_condition)) return(invisible(NULL))
  pc <- v$per_condition
  levs <- as.character(pc$Condition)
  k <- nrow(pc)
  st <- graph_style_complete(list(colours = colours, legend_title = "Group"))
  unit <- if (v$measure == "CV") " (%)" else ""
  all_pairs <- identical(v$comparisons, "all")
  sig_pairs <- v$ratios[v$ratios$Change != "No significant change", , drop = FALSE]
  if (all_pairs && nrow(sig_pairs) > 0) {
    span <- abs(match(sig_pairs$Group_2, levs) - match(sig_pairs$Group_1, levs))
    sig_pairs <- sig_pairs[order(span), , drop = FALSE]
  }
  y_max <- max(pc$upper, na.rm = TRUE)
  step <- 0.1 * y_max
  ylim <- c(0, if (all_pairs) y_max + step * (nrow(sig_pairs) + 0.8) else y_max * 1.08)
  pc$x <- seq_len(k)
  pc$Condition <- factor(levs, levels = levs)

  p <- ggplot2::ggplot(pc, ggplot2::aes(x = x))
  if (!all_pairs) {
    p <- p + ggplot2::geom_hline(yintercept = pc$estimate[levs == v$reference], linetype = 2,
                                 linewidth = gg_lw(2.5), colour = "#555555")
  }
  p <- p +
    ggplot2::geom_errorbar(ggplot2::aes(ymin = lower, ymax = upper, colour = Condition), width = 0.2, linewidth = gg_lw(3.5)) +
    ggplot2::geom_point(ggplot2::aes(y = estimate, fill = Condition, colour = Condition), shape = 21, size = gg_point(3), stroke = 1.5)
  if (all_pairs && nrow(sig_pairs) > 0) {
    br <- data.frame(x1 = match(sig_pairs$Group_1, levs), x2 = match(sig_pairs$Group_2, levs),
                     y = y_max + step * seq_len(nrow(sig_pairs)), label = sig_pairs$Significance)
    tick <- step * 0.3
    p <- p +
      ggplot2::geom_segment(data = br, ggplot2::aes(x = x1, xend = x2, y = y, yend = y), linewidth = gg_lw(2), inherit.aes = FALSE) +
      ggplot2::geom_segment(data = br, ggplot2::aes(x = x1, xend = x1, y = y, yend = y - tick), linewidth = gg_lw(2), inherit.aes = FALSE) +
      ggplot2::geom_segment(data = br, ggplot2::aes(x = x2, xend = x2, y = y, yend = y - tick), linewidth = gg_lw(2), inherit.aes = FALSE) +
      ggplot2::geom_text(data = br, ggplot2::aes(x = (x1 + x2) / 2, y = y + step * 0.1, label = label), vjust = 0,
                         size = gg_geom_text(1.8), inherit.aes = FALSE)
  } else if (nrow(sig_pairs) > 0) {
    sx <- match(sig_pairs$Group_2, levs)
    p <- p + ggplot2::annotate("text", x = sx, y = pc$upper[sx] + 0.02 * y_max, label = "*", vjust = 0, size = gg_geom_text(2.4))
  }
  p <- p +
    gg_group_scales(levs, st) +
    ggplot2::scale_x_continuous(breaks = seq_len(k), labels = levs) +
    ggplot2::coord_cartesian(xlim = c(0.4, k + 0.6), ylim = ylim, expand = FALSE, clip = "off") +
    ggplot2::labs(title = paste0(res$label, ": inter-individual variability"), x = "Group",
                  y = paste0(if (res$use_tank) "Within-tank " else "", v$measure, unit)) +
    beatox_theme(st)
  beatox_plot(p, hover_df(
    pc$x, pc$estimate,
    paste0(levs, ": ", v$measure, " = ", signif(pc$estimate, 4), "\n95 % CI: ", signif(pc$lower, 4), " - ", signif(pc$upper, 4))
  ))
}
