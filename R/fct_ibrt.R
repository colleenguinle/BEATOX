# IBR-T index (Integrative Biomarker Response - Threshold) - calculation functions ====
# Catteau et al. (2023) refined the IBRv2 index of Sanchez et al.
# (2013) by integrating only the variables whose deviation
# from the reference exceeds a threshold. Here, as the sample sizes of
# laboratory exposures do not allow robust threshold values to be
# defined, a variable is integrated for a condition when it
# differs significantly from the reference condition (adjusted p-value
# < alpha), with the tests of the Univariate tests module or the models
# of the Statistical models module (choice of the user).
#
# For each variable j and each condition k:
#   1. X_jk : mean of condition k: arithmetic mean (univariate tests) or
#             mean estimated by the model (statistical models, which
#             account for the tanks);
#   2. Y_jk = log10(X_jk / X_j0), X_j0 = mean of the reference (Y_j0 = 0);
#   3. sd(Y_j): standard deviation of Y_jk over all the conditions,
#      reference included (Y_j0 = 0; m + 1 values, divisor m), as in the
#      worked example of Catteau et al. (2023, Fig. 2);
#   4. A_jk = Y_jk / sd(Y_j)   (deviation index, sign kept);
#   5. IBR-T_k = mean of |A_jk| over the J variables selected for
#      condition k (significant vs reference); 0 when none is selected.
# The base of the logarithm cancels out in A_jk; log10 as in Catteau et al.
# (2023, Fig. 2), so that the values of Y are the same as in the article.

IBRT_MIN_CONDITIONS <- 3L


# Adjusted p-value of the comparison "condition vs reference" in a
# result of stats_analyse_variable() (reference or all-pairs mode).
ibrt_p_vs_reference <- function(res, condition, reference) {
  pw <- res$pairwise
  hit <- which((pw$Group_1 == reference & pw$Group_2 == condition) |
    (pw$Group_2 == reference & pw$Group_1 == condition))
  if (length(hit) == 0) {
    return(NA_real_)
  }
  pw$`p adjusted`[hit[1]]
}


#' Calculate the IBR-T index from the results of the statistical models
#'
#' Integrates the variables that differ significantly from the
#' reference condition into one index per condition, following Catteau et
#' al. (2023), with the selection of the variables based on statistical
#' significance (adjusted p-value of the comparison with the reference
#' condition lower than `alpha`) instead of predefined threshold values.
#'
#' @param results Named list of results of the statistical analysis, one
#'   per variable (element `results` of [beatox_stats()]).
#' @param reference Name of the reference condition (control).
#' @param alpha Significance threshold used to select the variables.
#'
#' @return A list with `indices` (one row per variable and
#'   condition: model mean, Y, A, adjusted p-value, selection), `ibrt`
#'   (one row per condition: number and names of the selected variables
#'   and IBR-T), `excluded` (variables that could not be used,
#'   with the reason) and `warnings`.
#' @references Catteau A et al. (2023) Journal of Environmental Management
#'   341:118049. Sanchez W et al. (2013) Environmental Science and
#'   Pollution Research 20:2721-2725.
#' @export
ibrt_calculate <- function(results, reference, alpha = STATS_DEFAULT_ALPHA) {
  if (length(results) == 0) stop("No result of the statistical models is available.")

  ok <- vapply(results, function(r) isTRUE(r$ok), logical(1))
  excluded <- data.frame(
    `Variable` = vapply(names(results)[!ok], stats_biomarker_label, character(1)),
    Reason = vapply(results[!ok], function(r) paste0("Analysis not possible: ", r$message), character(1)),
    check.names = FALSE, stringsAsFactors = FALSE
  )

  rows <- list()
  for (v in names(results)[ok]) {
    res <- results[[v]]
    est <- res$condition_estimates
    if (!reference %in% est$Condition) {
      excluded <- rbind(excluded, data.frame(
        `Variable` = res$label,
        Reason = paste0("No value for the reference group '", reference, "'."),
        check.names = FALSE, stringsAsFactors = FALSE
      ))
      next
    }
    x0 <- est$estimate[est$Condition == reference]
    others <- est[est$Condition != reference, , drop = FALSE]
    if (any(!is.finite(est$estimate)) || any(est$estimate <= 0)) {
      excluded <- rbind(excluded, data.frame(
        `Variable` = res$label,
        Reason = "A group mean is negative or zero: the log ratio (step 2) is not defined.",
        check.names = FALSE, stringsAsFactors = FALSE
      ))
      next
    }
    if (nrow(others) < IBRT_MIN_CONDITIONS - 1L) {
      excluded <- rbind(excluded, data.frame(
        `Variable` = res$label,
        Reason = paste0(
          "Fewer than ", IBRT_MIN_CONDITIONS, " groups with values (the standard ",
          "deviation of Y needs at least two groups besides the reference)."
        ),
        check.names = FALSE, stringsAsFactors = FALSE
      ))
      next
    }
    y <- log10(others$estimate / x0)
    sd_y <- stats::sd(c(0, y))
    a <- if (is.finite(sd_y) && sd_y > 0) y / sd_y else rep(NA_real_, length(y))
    p_adj <- vapply(others$Condition, function(cn) ibrt_p_vs_reference(res, cn, reference), numeric(1))
    rows[[v]] <- data.frame(
      `Variable` = res$label,
      Condition = others$Condition,
      `Mean (model)` = others$estimate,
      `Mean of the reference (model)` = x0,
      Y = y,
      `SD of Y` = sd_y,
      A = a,
      `|A|` = abs(a),
      `p adjusted vs reference` = p_adj,
      Selected = ifelse(!is.na(p_adj) & p_adj < alpha & !is.na(a), "Yes", "No"),
      Direction = ifelse(y > 0, "Induction", ifelse(y < 0, "Inhibition", "None")),
      check.names = FALSE, stringsAsFactors = FALSE
    )
    if (!(is.finite(sd_y) && sd_y > 0)) {
      excluded <- rbind(excluded, data.frame(
        `Variable` = res$label,
        Reason = "Same model mean in every group: SD of Y = 0.",
        check.names = FALSE, stringsAsFactors = FALSE
      ))
    }
  }

  if (length(rows) == 0) {
    stop("No variable can be used for the IBR-T index (see the reasons in the table of the variables not used).")
  }

  indices <- do.call(rbind, unname(rows))
  rownames(indices) <- NULL

  all_conditions <- unique(unlist(lapply(results[ok], function(r) r$levels)))
  conditions <- setdiff(all_conditions, reference)
  conditions <- conditions[conditions %in% indices$Condition]

  ibrt <- do.call(rbind, lapply(conditions, function(cn) {
    d <- indices[indices$Condition == cn & !is.na(indices$A), , drop = FALSE]
    sel <- d[d$Selected == "Yes", , drop = FALSE]
    data.frame(
      Condition = cn,
      `N variables` = nrow(d),
      `N selected (significant vs reference)` = nrow(sel),
      `Selected variables` = if (nrow(sel) == 0) "None" else paste(sel$`Variable`, collapse = ", "),
      `IBR-T` = if (nrow(sel) == 0) 0 else mean(sel$`|A|`),
      check.names = FALSE, stringsAsFactors = FALSE
    )
  }))

  warnings <- c(
    paste0(
      "The IBR-T index is relative to the groups of this study: the deviation ",
      "indices A are standardized by the standard deviation of Y over the groups ",
      "tested. Its values cannot be compared between studies with different groups."
    )
  )
  n_treat <- max(vapply(split(indices$Condition, indices$`Variable`), length, integer(1)))
  if (n_treat < 4) {
    warnings <- c(warnings, paste0(
      "Only ", n_treat, " groups besides the reference: the standard deviation of Y ",
      "is calculated from few values, so the deviation indices A are strongly ",
      "constrained. Interpret the index with caution, together with the effect sizes ",
      "of the Statistical models module."
    ))
  }

  list(
    indices = indices,
    ibrt = ibrt,
    excluded = excluded,
    reference = reference,
    alpha = alpha,
    warnings = warnings
  )
}


## Results of the significance tests, for the IBR-T --------------------------
# The IBR-T needs, for each variable, the mean of each group and the
# adjusted p-value of the comparison of each group with the reference.
# Two sources, chosen by the user:
#   "univariate": tests of the Univariate tests module (arithmetic means;
#                 automatic choice of the tests, each group vs the
#                 reference: Dunnett, Games-Howell or Dunn tests);
#   "models"    : generalized linear (mixed) models of the Statistical models
#                 module (means estimated by the model; default
#                 distribution, tank as random effect when present).

ibrt_results_univariate <- function(data, variables, reference, alpha = 0.05, p_adjust = "holm") {
  stats::setNames(lapply(variables, function(v) {
    res <- uni_analyse_safely(data = data, variable = v, alpha = alpha, comparisons = "reference",
                              reference = reference, p_adjust = p_adjust, test = "auto", protected = FALSE)
    if (!is.null(res$error)) return(list(ok = FALSE, message = res$error, label = stats_biomarker_label(v)))
    list(
      ok = TRUE, label = res$label, levels = res$levels,
      condition_estimates = data.frame(Condition = res$descriptive$Group, estimate = res$descriptive$Mean,
                                       stringsAsFactors = FALSE),
      pairwise = data.frame(Group_1 = res$pairwise$Group_1, Group_2 = res$pairwise$Group_2,
                            `p adjusted` = res$pairwise$`Adjusted p value`, check.names = FALSE,
                            stringsAsFactors = FALSE),
      test = res$global$Test
    )
  }), variables)
}

ibrt_results_models <- function(data, variables, reference, alpha = 0.05, has_tank = FALSE) {
  stats::setNames(lapply(variables, function(v) {
    tryCatch(
      stats_analyse_variable(data, v, alpha = alpha, comparisons = "reference", reference = reference,
                             has_tank = has_tank),
      error = function(e) list(ok = FALSE, message = conditionMessage(e), label = stats_biomarker_label(v))
    )
  }), variables)
}


## IBR without reference group (Beliaeff and Burgeot, 2002) -----------------
# For each variable j and group k:
#   1. X_jk : mean of the group;
#   2. Y_jk = (X_jk - mean_k X_jk) / sd_k(X_jk)  (standardized over the
#      groups, not relative to a control);
#   3. Z_jk = -Y_jk for a variable whose biological effect is an
#      inhibition (e.g., AChE), Z_jk = Y_jk for an activation;
#   4. S_jk = Z_jk + |min_k(Z_jk)| = Z_jk - min_k(Z_jk)  (S >= 0);
#   5. IBR_k = area of the star plot of the S_jk:
#      (1/2) sin(2 pi / n) sum_j S_j S_j+1  (variables in the order of the
#      table, the last one joined to the first);
#   6. the area depends on the order of the variables: the mean of the
#      area over all the orders of the variables is also given (exact
#      value: (1/2) sin(2 pi / n) [(sum S)^2 - sum S^2] / (n - 1)), and
#      IBR / n to compare indices with different numbers of variables
#      (Broeg and Lehtonen, 2006).
# Checked against the worked example of Beliaeff and Burgeot (2002, Table
# 3: station W3, AChE inhibited; S = 1.13, 1.50, 1.39, 2.21, IBR = 4.68).
#   inhibited : variables whose biological effect is an inhibition
ibr_original <- function(data, variables, inhibited = character(0)) {
  variables <- intersect(variables, names(data))
  levs <- levels(droplevels(factor(data$Condition)))
  rows <- list()
  excluded <- data.frame(`Variable` = character(0), Reason = character(0), check.names = FALSE)
  for (v in variables) {
    x <- tapply(data[[v]], factor(data$Condition, levels = levs), mean, na.rm = TRUE)
    if (any(!is.finite(x))) {
      excluded <- rbind(excluded, data.frame(Variable = stats_biomarker_label(v), Reason = "A group has no value.",
                                             check.names = FALSE))
      next
    }
    s <- stats::sd(x)
    if (!is.finite(s) || s == 0) {
      excluded <- rbind(excluded, data.frame(Variable = stats_biomarker_label(v), Reason = "Same mean in every group.",
                                             check.names = FALSE))
      next
    }
    y <- (x - mean(x)) / s
    inh <- v %in% inhibited
    z <- if (inh) -y else y
    rows[[v]] <- data.frame(
      Variable = stats_biomarker_label(v), Group = levs, Mean = as.numeric(x),
      Effect = if (inh) "Inhibition" else "Activation",
      Y = as.numeric(y), Z = as.numeric(z), S = as.numeric(z - min(z)),
      check.names = FALSE, stringsAsFactors = FALSE
    )
  }
  if (length(rows) < 3) stop("The IBR needs at least 3 variables that can be used.", call. = FALSE)
  values <- do.call(rbind, unname(rows))
  rownames(values) <- NULL
  vars <- unique(values$Variable)
  n <- length(vars)
  w <- sin(2 * pi / n) / 2
  ibr <- do.call(rbind, lapply(levs, function(g) {
    S <- values$S[values$Group == g][match(vars, values$Variable[values$Group == g])]
    area <- w * sum(S * c(S[-1], S[1]))
    mean_area <- w * (sum(S)^2 - sum(S^2)) / (n - 1)
    data.frame(Group = g, `N variables` = n, IBR = area, `IBR / n` = area / n,
               `IBR (mean over the orders of the variables)` = mean_area,
               check.names = FALSE, stringsAsFactors = FALSE)
  }))
  list(values = values, ibr = ibr, variables = vars, groups = levs, excluded = excluded)
}

# Star plot of the S values (one polygon per group).
ibr_plot_original <- function(x, style = list(), title = NULL) {
  st <- graph_style_complete(style)
  vars <- x$variables
  n <- length(vars)
  levs <- x$groups
  pal <- stats_cols(levs, st$colours)
  M <- do.call(rbind, lapply(levs, function(g) {
    d <- x$values[x$values$Group == g, , drop = FALSE]
    d$S[match(vars, d$Variable)]
  }))
  lim <- max(1, ceiling(max(M, na.rm = TRUE)))
  df <- as.data.frame(rbind(rep(lim, n), rep(0, n), M))
  names(df) <- vars
  if (is.null(style$size_axis_title)) st$size_axis_title <- st$size_axis_text * 0.8
  pos <- if (is.null(style$legend_pos)) "bottom" else st$legend_pos
  if (!pos %in% c("bottom", "right", "left", "none")) pos <- "bottom"
  show_legend <- pos != "none"
  ib <- x$ibr
  leg <- paste0(ib$Group, " (IBR/n = ", stats_fmt(ib$`IBR / n`, 3), ")")
  csi <- graphics::par("csi")
  side_in <- if (pos %in% c("right", "left")) {
    min(0.45 * graphics::par("din")[1], max(nchar(leg)) * 0.5 * st$size_legend * 0.8 * csi + 1.2)
  } else 0
  # bottom legend: title + one line per group, drawn in the bottom margin
  cex_leg <- st$size_legend * 0.8
  mar <- c(if (pos == "bottom") 1 + (length(levs) + 1.8) * 1.25 * cex_leg else 1, 1, 1.2 + st$size_title * 1.3, 1)
  if (side_in > 0) mar[if (pos == "right") 4 else 2] <- side_in / csi
  old <- par(mar = mar, family = st$font, bg = st$bg, xpd = NA)
  on.exit(par(old))
  fmsb::radarchart(
    df, axistype = 0, seg = lim, centerzero = TRUE, pcol = pal$dark, plwd = st$line_lwd, plty = 1,
    pfcol = grDevices::adjustcolor(pal$fill, alpha.f = 0.15), pty = 32,
    cglcol = st$col_grid, cglty = 1, cglwd = 1.2, vlabels = rep("", n), title = ""
  )
  graphics::mtext(graph_text(title, "IBR star plot (S values; no reference group)"), side = 3, line = 0.5,
                  cex = st$size_title, col = st$col_title, font = if (isTRUE(st$bold_title)) 2 else 1)
  theta <- seq(90, 450, length.out = n + 1)[seq_len(n)] * pi / 180
  # spokes from the center (fmsb starts them at the first grid polygon)
  graphics::segments(0, 0, cos(theta), sin(theta), col = st$col_grid, lwd = 1.2)
  star_scale_labels(theta, seq(0, lim), seq(0, lim) / lim, st$size_axis_text * 0.7, st$col_axis_text)
  text(1.18 * cos(theta), 1.1 * sin(theta), vars, cex = st$size_axis_title, col = st$col_axis_title)
  for (k in seq_along(levs)) {
    r <- M[k, ] / lim
    points(r * cos(theta), r * sin(theta), pch = st$point_shape, bg = pal$dark[k], col = pal$dark[k], cex = st$size_points)
    hover_record(r * cos(theta), r * sin(theta), paste0(vars, " - ", levs[k], "\nS = ", round(M[k, ], 3)))
  }
  if (pos == "bottom") graphics::legend(
    x = mean(graphics::par("usr")[1:2]), y = graphics::grconvertY(0, "npc", "user"),
    xjust = 0.5, yjust = 1, bty = "n",
    legend = leg, title = "Group", title.font = 2, title.col = st$col_legend_title,
    col = pal$dark, lwd = st$line_lwd, cex = cex_leg, text.col = "#000000", xpd = NA
  ) else if (side_in > 0) graphics::legend(
    x = graphics::grconvertX(if (pos == "right") 1 - side_in / graphics::par("din")[1] + 0.01 else 0.01, "ndc", "user"),
    y = 0, xjust = 0, yjust = 0.5, bty = "n",
    legend = leg, title = "Group", title.font = 2, title.col = st$col_legend_title, title.adj = 0,
    col = pal$dark, lwd = st$line_lwd, cex = st$size_legend * 0.8, text.col = "#000000", xpd = NA
  )
  invisible(NULL)
}


## Star plot (radar chart) of the deviation indices ------------------------
# all_variables = FALSE (default, the plot that illustrates the IBR-T):
#   one axis per variable selected for the IBR-T of at least
#   one condition. For a condition, a variable that is not selected is
#   drawn at 0 (open point): it does not enter its IBR-T.
# all_variables = TRUE (profile of the variables, NOT the IBR-T): one
#   axis per variable, every deviation index A drawn at its
#   value; open points for the variables not selected for the IBR-T of
#   the condition, gray axis names for the variables never selected.
# The grid is made of polygons (one per value of A); the reference
# (A = 0) is the dashed black polygon.

# Values of the scale of a star plot: written on the bisector of the first
# two axes (where no point is drawn), just outside each grid polygon, and
# slightly off the center so that the points drawn at the center do not
# hide the lowest value. theta: angles of the axes; r: radius of each
# value (0 = center, 1 = outer polygon).
star_scale_labels <- function(theta, values, r, cex, col) {
  n <- length(theta)
  phi <- theta[1] + pi / n
  rr <- r * cos(pi / n) + 0.05
  # when the values are too close to be read, one value in two is written
  # (always the extremes)
  gap <- if (length(rr) > 1) min(diff(rr)) else Inf
  if (gap < 1.3 * graphics::strheight("0", cex = cex) && length(values) > 3) {
    keep <- seq_along(values) %% 2 == length(values) %% 2
    keep[c(1, length(values))] <- TRUE
    values <- values[keep]; rr <- rr[keep]
  }
  rr <- pmax(rr, 0.11)
  graphics::text(rr * cos(phi), rr * sin(phi), values, cex = cex, col = col)
}

ibrt_plot_stars <- function(x, colours = NULL, all_variables = FALSE, style = list(), title = NULL) {
  st <- graph_style_complete(style)
  # variable names: "Axis titles" settings (same size as the axis labels
  # by default); axis labels: values of the scale
  if (is.null(style$size_axis_title)) st$size_axis_title <- st$size_axis_text
  if (is.null(colours)) colours <- st$colours
  ind <- x$indices[!is.na(x$indices$A), , drop = FALSE]
  selected_any <- unique(ind$`Variable`[ind$Selected == "Yes"])
  resp <- if (isTRUE(all_variables)) unique(ind$`Variable`) else selected_any
  conds <- x$ibrt$Condition
  n_axes <- length(resp)

  if (n_axes < 3) {
    plot.new()
    msg <- if (length(selected_any) == 0 && !isTRUE(all_variables)) {
      "No variable differs significantly from the reference:\nIBR-T = 0 for every group."
    } else {
      paste0(
        "Only ", n_axes, " variable", if (n_axes > 1) "s", " (",
        paste(resp, collapse = ", "), "):\na star plot needs at least 3 axes. See the tables below."
      )
    }
    text(0.5, 0.5, msg, cex = 1.3)
    return(invisible(NULL))
  }

  info <- lapply(conds, function(cn) {
    d <- ind[ind$Condition == cn, , drop = FALSE]
    i <- match(resp, d$`Variable`)
    sel <- !is.na(i) & d$Selected[i] %in% "Yes"
    a <- d$A[i]
    a[is.na(a)] <- 0
    if (!isTRUE(all_variables)) a[!sel] <- 0
    list(a = a, sel = sel, d = d, i = i)
  })
  lim <- max(2, ceiling(max(abs(unlist(lapply(info, `[[`, "a"))))))
  pal <- stats_cols(conds, colours)

  # Radar drawn with fmsb::radarchart(): rows 1-2 = maximum and minimum
  # of the axes, row 3 = reference (A = 0), then one row per condition.
  # Axes run counter-clockwise from the top; centerzero = TRUE puts the
  # minimum (-lim) at the center.
  df <- as.data.frame(rbind(
    rep(lim, n_axes), rep(-lim, n_axes), rep(0, n_axes),
    do.call(rbind, lapply(info, `[[`, "a"))
  ))
  names(df) <- resp

  # Legends (conditions; variable integrated or not). Bottom (default):
  # two columns below the radar. radarchart() always draws in a square of
  # -1.2..1.2: the part of that square below the lowest variable name is
  # used for the legends, and the bottom margin only adds the missing
  # height (so that no blank band is left under the radar). Right / left:
  # legends one above the other, in the margin.
  theta <- seq(90, 450, length.out = n_axes + 1)[seq_len(n_axes)] * pi / 180
  cex_l <- st$size_legend * 0.85
  n_rows <- max(1 + length(conds), 2) + 1
  csi <- graphics::par("csi")
  pos <- if (is.null(style$legend_pos)) "bottom" else st$legend_pos
  if (!pos %in% c("bottom", "right", "left", "none")) pos <- "bottom"
  show_legend <- pos != "none"
  side_legend <- pos %in% c("right", "left")
  leg1 <- c(x$reference, paste0(conds, " (IBR-T = ", stats_fmt(x$ibrt$`IBR-T`, 3), ")"))
  title2_side <- c("Variable integrated in the IBR-T", paste0("(p < ", x$alpha, " vs reference group)"))
  side_in <- if (side_legend) {
    min(0.45 * graphics::par("din")[1], max(nchar(c(leg1, title2_side))) * 0.5 * cex_l * csi + 1.2 * cex_l * csi * 2)
  } else 0
  legend_in <- if (show_legend && !side_legend) (n_rows * 1.3 + 0.6) * cex_l * csi else 0.3 * csi
  y_low <- min(1.1 * sin(theta)) - 0.1 * st$size_axis_title
  din <- graphics::par("din")
  top_in <- 3.2 * csi
  side_in <- 2 * csi
  space_below <- function(b) {
    hp <- din[2] - top_in - b
    sc <- min(din[1] - side_in, hp) / 2.4
    b + (hp - 2.4 * sc) / 2 + (y_low + 1.2) * sc
  }
  bs <- seq(0, din[2] / 2, by = 0.02)
  ok <- vapply(bs, space_below, numeric(1)) >= legend_in
  b_in <- if (any(ok)) bs[which(ok)[1]] else din[2] / 2
  mar <- c(b_in / csi, 1, 3.2, 1)
  if (side_legend) mar[if (pos == "right") 4 else 2] <- side_in / csi
  old <- par(mar = mar, xpd = NA, family = st$font, bg = st$bg)
  on.exit(par(old))

  fmsb::radarchart(
    df,
    axistype = 0, seg = 2 * lim, centerzero = TRUE,
    pcol = c("black", pal$dark), plwd = c(3.5, rep(st$line_lwd * 1.3, length(conds))),
    plty = c(2, rep(1, length(conds))), pty = 32,
    cglcol = st$col_grid, cglty = 1, cglwd = 1.4,
    vlabels = rep("", n_axes), title = ""
  )
  graphics::mtext(
    graph_text(title, if (isTRUE(all_variables)) {
      "Deviation indices of all the variables (not the IBR-T)"
    } else {
      "Deviation indices of the variables integrated in the IBR-T"
    }),
    side = 3, line = 0.8, cex = st$size_title, col = st$col_title, font = if (isTRUE(st$bold_title)) 2 else 1
  )

  # Positions used by radarchart() (needed for the labels, points and tooltips)
  rad <- function(a) (a + lim) / (2 * lim)
  px <- function(a) rad(a) * cos(theta)
  py <- function(a) rad(a) * sin(theta)

  # spokes from the center (fmsb starts them at the first grid polygon)
  graphics::segments(0, 0, cos(theta), sin(theta), col = st$col_grid, lwd = 1.4)

  # values of the scale, between the first two axes (not hidden by the points)
  star_scale_labels(theta, seq(-lim, lim), rad(seq(-lim, lim)), st$size_axis_text * 0.8, st$col_axis_text)

  # names of the variables (gray: not integrated for any condition)
  text(1.18 * cos(theta), 1.1 * sin(theta), resp,
    cex = st$size_axis_title,
    col = ifelse(resp %in% selected_any, st$col_axis_title, "#9a9a9a")
  )

  # reference points (A = 0)
  points(px(rep(0, n_axes)), py(rep(0, n_axes)), pch = 19, cex = 1.6)

  # conditions: filled points = variables integrated, open points = not integrated
  for (k in seq_along(conds)) {
    v <- info[[k]]
    points(px(v$a)[!v$sel], py(v$a)[!v$sel],
      pch = st$point_shape, bg = "white",
      col = pal$dark[k], cex = st$size_points * 1.9, lwd = 3.2
    )
    points(px(v$a)[v$sel], py(v$a)[v$sel],
      pch = st$point_shape, bg = pal$dark[k],
      col = pal$dark[k], cex = st$size_points * 2.2, lwd = 1.5
    )
    hover_record(
      px(v$a), py(v$a),
      paste0(
        resp, " - ", conds[k],
        "\nA = ", stats_fmt(v$d$A[v$i], 3),
        "\np adjusted vs ", x$reference, ": ", stats_format_p(v$d$`p adjusted vs reference`[v$i]),
        "\nIntegrated in the IBR-T: ", ifelse(v$sel, "Yes",
          if (isTRUE(all_variables)) "No" else "No (drawn at 0)"
        )
      )
    )
  }

  if (!show_legend) return(invisible(NULL))

  # Legends: two columns side by side, centered below the radar
  args1 <- list(
    bty = "n",
    legend = leg1,
    col = c("black", pal$dark), lty = c(2, rep(1, length(conds))),
    lwd = c(3.5, rep(4.5, length(conds))), seg.len = 2.4, y.intersp = 1.25
  )
  args2 <- list(
    bty = "n",
    legend = c("Yes", "No"),
    pch = st$point_shape, pt.bg = c("#444444", "white"), col = "#444444", pt.cex = c(2.6, 2.4),
    pt.lwd = c(1.5, 3), y.intersp = 1.25, x.intersp = 1.3
  )
  # (the titles are written separately, left-aligned above their column)
  title1 <- "Group"
  title2 <- paste0("Variable integrated in the IBR-T (p < ", x$alpha, " vs reference group)")
  cex_t <- function(cex) cex * st$size_legend_title / st$size_legend
  if (side_legend) {
    # legends one above the other, in the margin on the right or left
    x0 <- graphics::grconvertX(if (pos == "right") 1 - side_in / graphics::par("din")[1] + 0.01 else 0.01, "ndc", "user")
    line_h <- 1.6 * graphics::strheight("M", cex = cex_l)
    l1 <- do.call(graphics::legend, c(list(x = 0, y = 0, plot = FALSE, cex = cex_l), args1))
    l2 <- do.call(graphics::legend, c(list(x = 0, y = 0, plot = FALSE, cex = cex_l), args2))
    total <- line_h + l1$rect$h + 0.8 * line_h + 2 * line_h + l2$rect$h
    y <- total / 2
    text(x0, y, title1, adj = c(0, 1), font = 2, cex = cex_t(cex_l), col = st$col_legend_title)
    y <- y - line_h
    do.call(graphics::legend, c(list(x = x0, y = y, xjust = 0, yjust = 1, cex = cex_l), args1))
    y <- y - l1$rect$h - 0.8 * line_h
    text(x0, y, paste(title2_side, collapse = "\n"), adj = c(0, 1), font = 2, cex = cex_t(cex_l),
         col = st$col_legend_title)
    y <- y - 2 * line_h
    do.call(graphics::legend, c(list(x = x0, y = y, xjust = 0, yjust = 1, cex = cex_l), args2))
    return(invisible(NULL))
  }
  widths <- function(cex) {
    w1 <- max(
      do.call(graphics::legend, c(list(x = 0, y = 0, plot = FALSE, cex = cex), args1))$rect$w,
      graphics::strwidth(title1, cex = cex, font = 2)
    )
    w2 <- max(
      do.call(graphics::legend, c(list(x = 0, y = 0, plot = FALSE, cex = cex), args2))$rect$w,
      graphics::strwidth(title2, cex = cex, font = 2)
    )
    c(w1, w2)
  }
  # (smaller text only when the legends are wider than the figure)
  gap <- 0.15
  w <- widths(cex_l)
  usr_w <- 0.97 * diff(graphics::grconvertX(c(0, 1), "ndc", "user"))
  if (sum(w) + gap > usr_w) {
    cex_l <- cex_l * usr_w / (sum(w) + gap)
    w <- widths(cex_l)
  }
  x1 <- -(sum(w) + gap) / 2
  x2 <- x1 + w[1] + gap
  y_top <- y_low - 0.04
  line_h <- 1.6 * graphics::strheight("M", cex = cex_l)
  text(c(x1, x2), y_top, c(title1, title2), adj = c(0, 1), font = 2, cex = cex_t(cex_l),
       col = st$col_legend_title)
  do.call(graphics::legend, c(list(x = x1, y = y_top - line_h, xjust = 0, yjust = 1, cex = cex_l), args1))
  do.call(graphics::legend, c(list(x = x2, y = y_top - line_h, xjust = 0, yjust = 1, cex = cex_l), args2))
  invisible(NULL)
}
