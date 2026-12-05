# Multivariate analyses - calculation and graph functions ===================
# Module "Multivariate analyses" (ids prefixed with "multi_"). The data
# table has one row per individual: a column Sample, a column Group (or
# Condition), an optional column Tank and several numeric variables (any
# kind of numeric data).
#
#   PCA           : principal component analysis of the variables
#                   (standardized by default), scores of the individuals
#                   with the ellipses of the groups, correlation circle.
#   Correlations  : Spearman or Pearson correlations between the variables,
#                   p-values corrected for multiple tests; matrix ordered
#                   by hierarchical clustering, as in MetaboAnalyst.
#   Heatmap       : standardized values (z-scores; group means or
#                   individuals) with hierarchical clustering.
#   The correlation matrix and the heatmap share the same drawing function
#   (multi_matrix_figure: ggplot2 + ggdendro + patchwork), whose cells keep
#   the size chosen in the graph editor.
#   PERMANOVA     : permutational multivariate analysis of variance
#                   (Anderson, 2001) on Euclidean distances, pairwise
#                   comparisons, and test of the homogeneity of the
#                   multivariate dispersions (PERMDISP, Anderson, 2006).
#   IBR-T / IBR   : see fct_ibrt.R.

MULTI_MISSING <- c(
  "Replaced by the median of the variable" = "median",
  "Replaced by the mean of the variable" = "mean",
  "Individuals with a missing value removed" = "complete"
)

# "data": ellipse expected to contain 95 % of the individuals of the group
# (normal distribution of the scores; same ellipses as MetaboAnalyst and
# ellipse::ellipse()); "confidence": 95 % confidence ellipse of the group
# centroid (mean of the scores of the group), smaller with more individuals.
MULTI_ELLIPSES <- c(
  "95 % of the individuals of the group (spread)" = "data",
  "95 % confidence ellipse of the group centroid" = "confidence",
  "No ellipse" = "none"
)

MULTI_CLUSTER_METHODS <- c(
  "Ward (ward.D2)" = "ward.D2",
  "Complete linkage" = "complete",
  "Average linkage (UPGMA)" = "average"
)

MULTI_PERMUTATIONS <- c("999" = 999, "9999 (recommended for publication)" = 9999)


## Data matrix ------------------------------------------------------------------

#   data      : data of stats_prepare_data() (Sample, Condition, variables)
#   variables : variables used
#   missing   : treatment of the missing values: "mean", "median" or
#               "min5" (replaced by the mean, the median or 1/5 of the
#               minimum of the variable, a usual estimate of the detection
#               limit for left-censored data, e.g. metabolomics), or
#               "complete" (individuals with a missing value removed)
#   scale     : "zscore" (x - mean) / sd, "pareto" (x - mean) / sqrt(sd)
#               or "none" (centered only); TRUE / FALSE accepted
#   log       : TRUE to take log10 of the values first (positive values)
multi_matrix <- function(data, variables, missing = "median", scale = "zscore", log = FALSE) {
  if (isTRUE(scale)) scale <- "zscore"
  if (isFALSE(scale)) scale <- "none"
  variables <- intersect(variables, names(data))
  if (length(variables) < 2) stop("Select at least two variables.", call. = FALSE)
  X <- as.matrix(data[, variables, drop = FALSE])
  storage.mode(X) <- "double"
  keep_var <- colSums(!is.na(X)) >= 3
  dropped <- variables[!keep_var]
  if (any(!keep_var)) {
    variables <- variables[keep_var]
    X <- X[, keep_var, drop = FALSE]
  }
  if (length(variables) < 2) stop("Fewer than two variables with at least 3 values.", call. = FALSE)
  n_na <- sum(is.na(X))
  rows <- seq_len(nrow(X))
  if (identical(missing, "complete")) {
    rows <- which(stats::complete.cases(X))
    X <- X[rows, , drop = FALSE]
  } else {
    for (j in seq_len(ncol(X))) {
      fill <- switch(
        missing,
        median = stats::median(X[, j], na.rm = TRUE),
        min5 = min(X[, j], na.rm = TRUE) / 5,
        mean(X[, j], na.rm = TRUE)
      )
      X[is.na(X[, j]), j] <- fill
    }
  }
  if (nrow(X) < 3) stop("Fewer than 3 individuals without missing values.", call. = FALSE)
  if (isTRUE(log)) {
    if (any(X <= 0)) stop("The log transformation needs strictly positive values.", call. = FALSE)
    X <- log10(X)
  }
  sds <- apply(X, 2, stats::sd)
  const <- !is.finite(sds) | sds == 0
  if (any(const)) {
    dropped <- c(dropped, variables[const])
    X <- X[, !const, drop = FALSE]
    variables <- variables[!const]
    sds <- sds[!const]
    if (length(variables) < 2) stop("Fewer than two variables that vary.", call. = FALSE)
  }
  Zc <- sweep(X, 2, colMeans(X), "-")
  Z <- switch(
    scale,
    zscore = sweep(Zc, 2, sds, "/"),
    pareto = sweep(Zc, 2, sqrt(sds), "/"),
    Zc
  )
  rownames(Z) <- data$Sample[rows]
  groups <- droplevels(factor(data$Condition[rows]))
  list(
    X = X, Z = Z, variables = variables,
    groups = groups, samples = data$Sample[rows], rows = rows,
    n_missing = n_na, missing = missing, scale = scale, log = isTRUE(log),
    n_removed = nrow(data) - length(rows),
    dropped = dropped
  )
}

# Skewness of each variable (raw values and log10 values), to justify the
# log10 transformation: skewness g1 = mean((x - m)^3) / sd^3.
multi_skewness <- function(data, variables) {
  sk <- function(x) {
    x <- x[is.finite(x)]
    if (length(x) < 3 || stats::sd(x) == 0) return(NA_real_)
    m <- mean(x)
    mean((x - m)^3) / (mean((x - m)^2))^1.5
  }
  rows <- lapply(variables, function(v) {
    x <- data[[v]]
    pos <- all(x[!is.na(x)] > 0)
    s_raw <- sk(x)
    s_log <- if (pos) sk(log10(x)) else NA_real_
    data.frame(
      Variable = stats_biomarker_label(v),
      Skewness = s_raw,
      `Skewness after log10` = s_log,
      `log10 recommended` = if (!is.na(s_log) && abs(s_raw) > 1 && abs(s_log) < abs(s_raw)) "Yes" else
        if (!pos) "Not possible (values <= 0)" else "No",
      check.names = FALSE, stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

# Sentence describing the data used by the analyses on standardized data.
multi_data_text <- function(m) {
  paste0(
    "z-scores", if (isTRUE(m$log)) " of the log10 values" else " of the raw values", "; missing values: ",
    switch(m$missing, complete = "individuals removed", median = "replaced by the median", "replaced by the mean"),
    " (", nrow(m$Z), " individuals, ", length(m$variables), " variables)."
  )
}

# Sentence describing the treatment of the missing values.
multi_missing_text <- function(m) {
  if (m$n_missing == 0) return("No missing values.")
  if (identical(m$missing, "complete")) {
    paste0(m$n_missing, " missing value(s): ", m$n_removed, " individual(s) removed.")
  } else {
    paste0(m$n_missing, " missing value(s) replaced by ", switch(
      m$missing, median = "the median", min5 = "1/5 of the minimum", "the mean"
    ), " of the variable.")
  }
}


## PCA ----------------------------------------------------------------------

multi_pca <- function(m) {
  pc <- stats::prcomp(m$Z, center = FALSE, scale. = FALSE)
  k <- length(pc$sdev)
  eig <- pc$sdev^2
  var_pct <- 100 * eig / sum(eig)
  eigen_table <- data.frame(
    Component = paste0("PC", seq_len(k)),
    Eigenvalue = eig,
    `Variance (%)` = var_pct,
    `Cumulative variance (%)` = cumsum(var_pct),
    check.names = FALSE
  )
  # correlations of the variables with the components (standardized
  # data), contributions of the variables (%)
  cor_var <- stats::cor(m$Z, pc$x)
  contrib <- 100 * pc$rotation^2
  colnames(cor_var) <- colnames(contrib) <- paste0("PC", seq_len(k))
  list(
    prcomp = pc, eigen = eigen_table, var_pct = var_pct,
    scores = pc$x, cor = cor_var, contrib = contrib,
    groups = m$groups, samples = m$samples, variables = m$variables, scale = m$scale
  )
}

# Points of an ellipse: center, covariance, radius.
multi_ellipse <- function(center, S, r, n = 100) {
  e <- eigen(S, symmetric = TRUE)
  if (any(!is.finite(e$values)) || any(e$values < 0)) return(NULL)
  a <- seq(0, 2 * pi, length.out = n)
  circle <- cbind(cos(a), sin(a))
  pts <- circle %*% diag(sqrt(e$values) * r) %*% t(e$vectors)
  sweep(pts, 2, center, "+")
}

# Scores of the individuals on two components, with the ellipses of the
# groups (ggplot2).
#   ellipse : "data" (ellipse containing 95 % of the individuals of the
#             group), "confidence" (95 % confidence ellipse of the group
#             centroid) or "none"
#   centroid_names : names of the groups written above their centroid
multi_plot_pca_scores <- function(pca, axes = c(1, 2), ellipse = "data", centroids = TRUE,
                                  labels = FALSE, style = list(), title = NULL, x_label = NULL, y_label = NULL,
                                  centroid_names = TRUE) {
  st <- graph_style_complete(style)
  i <- axes[1]
  j <- axes[2]
  levs <- levels(pca$groups)
  d <- data.frame(PCx = pca$scores[, i], PCy = pca$scores[, j], Condition = pca$groups, Sample = pca$samples)

  ell <- NULL
  if (ellipse != "none") {
    ell <- do.call(rbind, lapply(levs, function(g) {
      P <- as.matrix(d[d$Condition == g, c("PCx", "PCy")])
      if (nrow(P) < 3) return(NULL)
      n <- nrow(P)
      # data ellipse: 95 % of the individuals (normal scores, as
      # ellipse::ellipse); confidence ellipse of the centroid: exact
      # Hotelling T2 region for the mean of n points in 2 dimensions
      r <- if (ellipse == "data") {
        sqrt(stats::qchisq(0.95, 2))
      } else {
        sqrt(2 * (n - 1) / (n * (n - 2)) * stats::qf(0.95, 2, n - 2))
      }
      e <- multi_ellipse(colMeans(P), stats::cov(P), r)
      if (is.null(e)) return(NULL)
      data.frame(PCx = e[, 1], PCy = e[, 2], Condition = factor(g, levels = levs))
    }))
  }
  cen <- stats::aggregate(cbind(PCx, PCy) ~ Condition, data = d, FUN = mean)

  p <- ggplot2::ggplot(d, ggplot2::aes(PCx, PCy)) +
    ggplot2::geom_hline(yintercept = 0, linetype = 2, colour = "#9a9a9a") +
    ggplot2::geom_vline(xintercept = 0, linetype = 2, colour = "#9a9a9a")
  if (!is.null(ell) && nrow(ell) > 0) {
    p <- p + ggplot2::geom_polygon(data = ell, ggplot2::aes(fill = Condition, colour = Condition),
                                   alpha = 0.18, linewidth = gg_lw(2))
  }
  p <- p + ggplot2::geom_point(ggplot2::aes(fill = Condition, colour = Condition), shape = st$point_shape,
                               size = gg_point(st$size_points), alpha = st$point_alpha, stroke = 0.7)
  if (isTRUE(labels)) {
    p <- p + ggplot2::geom_text(ggplot2::aes(label = Sample), vjust = -0.9, size = gg_geom_text(st$size_axis_text * 0.6),
                                colour = st$col_axis_text, family = st$font)
  }
  if (isTRUE(centroids)) {
    p <- p +
      ggplot2::geom_point(data = cen, ggplot2::aes(PCx, PCy), fill = unname(stats_cols(levs, st$colours)$dark[match(cen$Condition, levs)]),
                          colour = "white", shape = st$point_shape, size = gg_point(st$size_mean) * 0.85, stroke = 1.2)
    if (isTRUE(centroid_names)) {
      p <- p + ggplot2::geom_text(data = cen, ggplot2::aes(PCx, PCy, label = Condition), vjust = -1.3, fontface = "bold",
                                  size = gg_geom_text(st$size_annot * 0.75), colour = st$col_annot, family = st$font)
    }
  }
  p <- p +
    gg_group_scales(levs, st) +
    # room for the names of the centroids and of the individuals
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = 0.08)) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0.06, 0.12))) +
    ggplot2::labs(
      title = gg_title(graph_text(title, "PCA - individuals")),
      x = graph_text(x_label, sprintf("PC%d (%.1f %%)", i, pca$var_pct[i])),
      y = graph_text(y_label, sprintf("PC%d (%.1f %%)", j, pca$var_pct[j]))
    ) +
    beatox_theme(st)
  beatox_plot(p, hover_df(d$PCx, d$PCy, paste0(d$Sample, " (", d$Condition, ")\nPC", i, ": ", signif(d$PCx, 3),
                                                "\nPC", j, ": ", signif(d$PCy, 3))))
}

# Correlation circle: correlations of the variables with two components.
# The names of the variables are written beyond the tips of the arrows; the
# axes are widened for the longest name (no name cut at the edge).
#   colour_by : "none" (one color, menu "Arrows and circle") or "cos2"
#               (quality of representation of each variable on the two
#               components: cos2 = r(PCx)^2 + r(PCy)^2, color gradient)
MULTI_COS2_COLOURS <- c("#00AFBB", "#E7B800", "#FC4E07")
multi_plot_pca_variables <- function(pca, axes = c(1, 2), style = list(), title = NULL, x_label = NULL,
                                     y_label = NULL, colour_by = c("none", "cos2")) {
  colour_by <- match.arg(colour_by)
  st <- graph_style_complete(style)
  if (is.null(style$legend_pos)) st$legend_pos <- "right"
  i <- axes[1]
  j <- axes[2]
  C <- data.frame(Variable = rownames(pca$cor), x = pca$cor[, i], y = pca$cor[, j])
  C$cos2 <- C$x^2 + C$y^2
  by_cos2 <- identical(colour_by, "cos2")
  a <- seq(0, 2 * pi, length.out = 200)
  circle <- data.frame(x = cos(a), y = sin(a))
  ang <- atan2(C$y, C$x)
  r <- sqrt(C$x^2 + C$y^2)
  C$lx <- (r + 0.05) * cos(ang)
  C$ly <- (r + 0.05) * sin(ang)
  C$hjust <- ifelse(abs(cos(ang)) < 0.3, 0.5, ifelse(C$x >= 0, 0, 1))
  C$vjust <- ifelse(abs(cos(ang)) < 0.3, ifelse(C$y >= 0, 0, 1), 0.5)
  name_pt <- gg_text(st$size_annot * 0.75)
  # limits of the axes: room for each name beyond the tip of its arrow, for
  # a panel of about 16 cm (figure of 8 inches; same proportions on screen):
  # a name of width w cm ending at |x| + w * 2L / 16 must stay below L
  w <- multi_text_cm(nchar(C$Variable), name_pt) / 8
  h <- multi_line_cm(name_pt) / 8
  need <- ifelse(C$hjust == 0.5, abs(C$ly) / (1 - pmin(0.5, h)), abs(C$lx) / (1 - pmin(0.5, w)))
  lim <- max(1.12, min(2.2, max(need) + 0.04))
  p <- ggplot2::ggplot() +
    ggplot2::geom_path(data = circle, ggplot2::aes(x, y), colour = st$col_circle, linewidth = gg_lw(1.5)) +
    ggplot2::geom_hline(yintercept = 0, linetype = 2, colour = "#9a9a9a") +
    ggplot2::geom_vline(xintercept = 0, linetype = 2, colour = "#9a9a9a") +
    (if (by_cos2) {
      ggplot2::geom_segment(data = C, ggplot2::aes(x = 0, y = 0, xend = x, yend = y, colour = cos2),
                            linewidth = gg_lw(st$arrow_lwd * 0.6),
                            arrow = grid::arrow(length = grid::unit(0.25, "cm")))
    } else {
      ggplot2::geom_segment(data = C, ggplot2::aes(x = 0, y = 0, xend = x, yend = y), colour = st$col_arrows,
                            linewidth = gg_lw(st$arrow_lwd * 0.6),
                            arrow = grid::arrow(length = grid::unit(0.25, "cm")))
    }) +
    (if (by_cos2) {
      ggplot2::geom_text(data = C, ggplot2::aes(lx, ly, label = Variable, hjust = hjust, vjust = vjust, colour = cos2),
                         size = gg_geom_text(st$size_annot * 0.75), family = st$font, show.legend = FALSE)
    } else {
      ggplot2::geom_text(data = C, ggplot2::aes(lx, ly, label = Variable, hjust = hjust, vjust = vjust),
                         size = gg_geom_text(st$size_annot * 0.75), colour = st$col_annot, family = st$font)
    }) +
    (if (by_cos2) {
      ggplot2::scale_colour_gradientn(colours = MULTI_COS2_COLOURS, limits = c(0, 1), name = "cos2")
    }) +
    ggplot2::scale_x_continuous(limits = c(-lim, lim), expand = c(0, 0), breaks = seq(-1, 1, 0.5)) +
    ggplot2::scale_y_continuous(limits = c(-lim, lim), expand = c(0, 0), breaks = seq(-1, 1, 0.5)) +
    ggplot2::coord_equal(clip = "off") +
    ggplot2::labs(
      title = gg_title(graph_text(title, "PCA - correlation circle of the variables")),
      x = graph_text(x_label, sprintf("PC%d (%.1f %%)", i, pca$var_pct[i])),
      y = graph_text(y_label, sprintf("PC%d (%.1f %%)", j, pca$var_pct[j]))
    ) +
    beatox_theme(st)
  beatox_plot(p, hover_df(C$x, C$y, paste0(C$Variable, "\nr with PC", i, ": ", round(C$x, 3),
                                           "\nr with PC", j, ": ", round(C$y, 3),
                                           "\ncos2: ", round(C$cos2, 3))))
}

# Scree plot: percentage of variance of each component.
multi_plot_scree <- function(pca, style = list()) {
  st <- graph_style_complete(style)
  d <- data.frame(PC = seq_along(pca$var_pct), v = pca$var_pct)
  d$cum <- cumsum(d$v) * max(d$v) / 100
  p <- ggplot2::ggplot(d, ggplot2::aes(PC, v)) +
    ggplot2::geom_col(fill = "#8fb3d9", colour = "#2e5c8a", width = 0.7) +
    ggplot2::geom_line(ggplot2::aes(y = cum), colour = "#b04a3a", linewidth = gg_lw(2)) +
    ggplot2::geom_point(ggplot2::aes(y = cum), colour = "#b04a3a", size = gg_point(1)) +
    ggplot2::geom_text(ggplot2::aes(label = sprintf("%.1f", v)), vjust = -0.5, size = gg_geom_text(st$size_axis_text * 0.6)) +
    ggplot2::scale_x_continuous(breaks = d$PC, labels = paste0("PC", d$PC)) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.12))) +
    ggplot2::labs(title = "Scree plot (line: cumulative variance, scaled)", x = NULL, y = "Variance explained (%)") +
    beatox_theme(st) + ggplot2::theme(plot.title = ggplot2::element_text(size = gg_text(1.4)))
  beatox_plot(p, NULL)
}


## Correlations ----------------------------------------------------------------

#   data      : data of stats_prepare_data(); missing values: pairwise
#   method    : "spearman" or "pearson"
#   p_adjust  : correction of the p-values (over all the pairs)
#   group     : NULL (all the individuals) or the groups included
multi_correlations <- function(data, variables, method = "spearman", p_adjust = "holm", group = NULL) {
  all_groups <- levels(droplevels(factor(data$Condition)))
  group <- intersect(group, all_groups)
  if (length(group) > 0 && length(group) < length(all_groups)) {
    data <- data[as.character(data$Condition) %in% group, , drop = FALSE]
  } else {
    group <- NULL
  }
  variables <- intersect(variables, names(data))
  p <- length(variables)
  if (p < 2) stop("Select at least two variables.", call. = FALSE)
  R <- P <- N <- matrix(NA_real_, p, p, dimnames = list(variables, variables))
  diag(R) <- 1
  pairs <- utils::combn(p, 2)
  for (k in seq_len(ncol(pairs))) {
    a <- pairs[1, k]
    b <- pairs[2, k]
    x <- data[[variables[a]]]
    y <- data[[variables[b]]]
    ok <- !is.na(x) & !is.na(y)
    n <- sum(ok)
    N[a, b] <- N[b, a] <- n
    if (n < 4 || stats::sd(x[ok]) == 0 || stats::sd(y[ok]) == 0) next
    ct <- suppressWarnings(stats::cor.test(x[ok], y[ok], method = method, exact = FALSE))
    R[a, b] <- R[b, a] <- unname(ct$estimate)
    P[a, b] <- P[b, a] <- ct$p.value
  }
  long <- data.frame(
    `Variable 1` = variables[pairs[1, ]],
    `Variable 2` = variables[pairs[2, ]],
    N = N[t(pairs)],
    r = R[t(pairs)],
    `p value` = P[t(pairs)],
    check.names = FALSE, stringsAsFactors = FALSE
  )
  long$`Adjusted p value` <- stats::p.adjust(long$`p value`, method = p_adjust)
  PA <- matrix(NA_real_, p, p, dimnames = list(variables, variables))
  PA[t(pairs)] <- long$`Adjusted p value`
  PA[t(pairs[2:1, , drop = FALSE])] <- long$`Adjusted p value`
  list(r = R, p = P, p_adj = PA, n = N, table = long, method = method, p_adjust = p_adjust,
       group = if (is.null(group)) "all groups" else paste(group, collapse = ", "))
}

MULTI_DIVERGING_PALETTE <- c("#2166AC", "#67A9CF", "#F7F7F7", "#EF8A62", "#B2182B")

# Correlation matrix, presented as in MetaboAnalyst (correlation heatmap
# drawn by pheatmap): full matrix, variables ordered by hierarchical
# clustering (here: distance 1 - r, average linkage) with the dendrograms, names
# of the variables on the right and below the matrix (no overlap with the
# cells). Drawn by multi_matrix_figure() (ggplot2).
#   insig  : display of the significance (adjusted p-values): "stars"
#            (stars on the significant correlations), "cross"
#            (non-significant correlations crossed out), "blank"
#            (non-significant correlations left empty), "none"
#   layout : "full" (full matrix) or "lower" (lower triangle, names on the
#            left and below; no dendrogram)
#   order  : "cluster" (hierarchical clustering) or "table" (order of the
#            data table)
#   width_cm : width available (automatic cells fill it, square cells)
# Default sizes of the names of the variables and of the texts in the
# cells (coefficients, stars) of the correlation matrix.
MULTI_COR_TEXT <- c(names = 2.1, values = 2, stars = 2)

multi_plot_correlations <- function(cr, style = list(), show_values = FALSE, alpha = 0.05, title = NULL,
                                    insig = "stars", layout = "full", order = "cluster", width_cm = NULL) {
  st <- graph_style_complete(style)
  if (is.null(style$size_axis_text)) st$size_axis_text <- MULTI_COR_TEXT[["names"]]
  if (is.null(style$size_values)) st$size_values <- MULTI_COR_TEXT[["values"]]
  if (is.null(style$size_stars)) st$size_stars <- MULTI_COR_TEXT[["stars"]]
  if (is.null(style$legend_pos)) st$legend_pos <- "right"
  # vertical column names, as in the application (no overlap)
  if (is.null(style$x_angle)) st$x_angle <- 90
  if (is.null(style$cell_digits)) st$cell_digits <- 2
  if (is.null(style$key_title)) st$key_title <- "r"
  p <- nrow(cr$r)
  R0 <- cr$r
  R0[is.na(R0)] <- 0
  diag(R0) <- 1
  hc <- NULL
  o <- seq_len(p)
  if (identical(order, "cluster") && p >= 3) {
    hc <- stats::hclust(stats::as.dist(1 - R0), method = "average")
    o <- hc$order
  }
  R <- cr$r[o, o, drop = FALSE]
  diag(R) <- 1
  P <- cr$p_adj[o, o, drop = FALSE]
  diag(P) <- NA
  off <- row(R) != col(R)
  sig <- !is.na(P) & P < alpha
  stars <- ifelse(sig & P < 0.001, "***", ifelse(sig & P < 0.01, "**", ifelse(sig, "*", "")))
  lab <- matrix("", p, p, dimnames = dimnames(R))
  if (isTRUE(show_values)) {
    lab[off & !is.na(R)] <- formatC(R[off & !is.na(R)], format = "f", digits = st$cell_digits)
  }
  star_mat <- if (identical(insig, "stars")) matrix(stars, p, p) else NULL
  cross <- if (identical(insig, "cross")) off & !sig else NULL
  blank <- if (identical(insig, "blank")) off & !sig else NULL
  # non-significant correlations left blank: no coefficient either
  if (!is.null(blank)) lab[blank] <- ""
  row_side <- "right"
  if (identical(layout, "lower") && p >= 2) {
    # lower triangle without the diagonal
    R[upper.tri(R, diag = TRUE)] <- NA
    keep_r <- 2:p
    keep_c <- 1:(p - 1)
    R <- R[keep_r, keep_c, drop = FALSE]
    lab <- lab[keep_r, keep_c, drop = FALSE]
    if (!is.null(star_mat)) star_mat <- star_mat[keep_r, keep_c, drop = FALSE]
    if (!is.null(cross)) cross <- cross[keep_r, keep_c, drop = FALSE]
    if (!is.null(blank)) blank <- blank[keep_r, keep_c, drop = FALSE]
    hc <- NULL
    row_side <- "left"
  }
  s <- max(0.45, min(1.2, 16 / p))
  multi_matrix_figure(
    R, st, fill_limits = c(-1, 1), fill_title = st$key_title, labels = lab, stars = star_mat, cross = cross, blank = blank,
    row_tree = hc, col_tree = hc, row_side = row_side, cell_auto = c(s, s), width_cm = width_cm, square = TRUE,
    title = graph_text(title, paste0(if (cr$method == "spearman") "Spearman" else "Pearson",
                                     " correlations (", cr$group, ")"))
  )
}


## Matrix figures (correlations, heatmap) ---------------------------------------

# Width (cm) of a text of n characters at a size of pt points (mean width
# of a character: about 0.55 of the size), and height (cm) of a line.
multi_text_cm <- function(n, pt) n * pt * 0.55 / 72 * 2.54
multi_line_cm <- function(pt) pt / 72 * 2.54

# Dendrogram (ggdendro) whose leaves are at the positions 1..n of the cells.
#   side : "top" (columns; leaves at the bottom) or "left" (rows from top to
#          bottom; leaves on the right)
multi_dendro_plot <- function(hc, n, side = "top", st) {
  seg <- ggdendro::segment(ggdendro::dendro_data(stats::as.dendrogram(hc), type = "rectangle"))
  p <- ggplot2::ggplot(seg) + ggplot2::theme_void() +
    ggplot2::theme(plot.background = ggplot2::element_rect(fill = st$bg, colour = NA),
                   plot.margin = ggplot2::margin(0, 0, 0, 0), legend.position = "none")
  lw <- gg_lw(st$dendro_lwd)
  if (side == "top") {
    p + ggplot2::geom_segment(ggplot2::aes(x = x, y = y, xend = xend, yend = yend), linewidth = lw,
                              colour = st$col_dendro) +
      ggplot2::scale_x_continuous(limits = c(0.5, n + 0.5), expand = c(0, 0)) +
      ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.04)))
  } else {
    # leaves from top to bottom: same order as the rows of the matrix
    p + ggplot2::geom_segment(ggplot2::aes(x = y, y = x, xend = yend, yend = xend), linewidth = lw,
                              colour = st$col_dendro) +
      ggplot2::scale_x_reverse(expand = ggplot2::expansion(mult = c(0.04, 0))) +
      ggplot2::scale_y_reverse(limits = c(n + 0.5, 0.5), expand = c(0, 0))
  }
}

# Figure of a matrix of colored cells with its dendrograms (ggplot2 for the
# cells, ggdendro for the dendrograms, patchwork for the assembly). The
# size of the figure is computed from the size of the cells (graph editor:
# cell width and height, size of the dendrograms), so that the cells keep
# their size on screen and in the downloaded files.
#   M          : matrix of the values, rows (from top to bottom) and columns
#                in the order of the figure; NA: cell not drawn
#   st         : complete style (graph_style_complete())
#   fill_limits, fill_title : limits and title of the color key
#   labels     : matrix of the texts written in the cells (NULL: none)
#   stars      : matrix of the significance stars (NULL: none), drawn with
#                their own size (st$size_stars), below the value if any
#   cross      : logical matrix of the cells crossed out (NULL: none)
#   blank      : logical matrix of the cells drawn empty (NULL: none)
#   row_tree, col_tree : hclust of the rows / columns, leaves in the order of
#                M (NULL: no dendrogram)
#   row_groups : group of each row, shown by a colored band (NULL: none)
#   col_groups : group of each column, shown by a colored band above the
#                cells (NULL: none)
#   row_side   : side of the names of the rows ("right" or "left")
#   cell_auto  : c(width, height) of the cells (cm) when they are automatic
#   width_cm   : width available for the figure (cm): automatic cells as
#                wide as possible to fill it (NULL: cell_auto)
#   square     : automatic cells square (height = width)
#   height_ratio : automatic height of the cells = width x height_ratio
#                (up to 30 rows; NULL: cell_auto)
# The color key follows st$legend_pos; the legend of the colored band of
# the groups follows st$group_legend_pos (its own position).
# Returns a beatox_plot with an element size: c(width, height) in inches.
multi_matrix_figure <- function(M, st, fill_limits, fill_title, labels = NULL, stars = NULL, cross = NULL, blank = NULL,
                                row_tree = NULL, col_tree = NULL, row_groups = NULL, col_groups = NULL,
                                row_side = "right", cell_auto = c(1, 1), title = NULL, width_cm = NULL,
                                square = FALSE, height_ratio = NULL) {
  nr <- nrow(M)
  nc <- ncol(M)
  # text sizes (pt): names of the rows smaller with many automatic rows
  col_pt <- gg_text(st$size_axis_text * 0.8)
  row_pt <- if (st$cell_height == 0 && nr > 30) col_pt * 0.55 else col_pt
  leg_pt <- gg_text(st$size_legend * 0.9)
  legt_pt <- gg_text(st$size_legend_title)
  pos <- st$legend_pos
  vertical <- pos %in% c("right", "left")
  levs_r <- if (is.null(row_groups)) character(0) else levels(droplevels(factor(row_groups)))
  levs_c <- if (is.null(col_groups)) character(0) else levels(droplevels(factor(col_groups)))
  levs <- union(levs_r, levs_c)
  show_top <- !is.null(col_tree) && st$dendro_col_size > 0
  show_left <- !is.null(row_tree) && st$dendro_row_size > 0
  dw <- if (show_left) st$dendro_row_size else 0.01
  dh <- if (show_top) st$dendro_col_size else 0.01
  # widths (cm) besides the cells: names of the rows, legends
  row_lab <- multi_text_cm(max(nchar(rownames(M)), 1), row_pt) + 0.4
  key_w <- max(0.45 + 0.3 + multi_text_cm(4, leg_pt), multi_text_cm(nchar(fill_title), legt_pt)) + 0.6
  # legend of the groups (colored band): own position
  gpos <- st$group_legend_pos
  show_gleg <- length(levs) > 0 && gpos != "none"
  gleg_side <- show_gleg && gpos %in% c("right", "left")
  gleg_w <- if (gleg_side) {
    max(0.9 + multi_text_cm(max(nchar(levs)), leg_pt), multi_text_cm(nchar(st$group_legend_title), legt_pt)) + 0.6
  } else 0
  gleg_h <- if (show_gleg && !gleg_side) 1.8 * multi_line_cm(max(leg_pt, legt_pt)) + 0.6 else 0
  leg_w <- if (vertical) key_w else 0
  cw <- if (st$cell_width > 0) st$cell_width else cell_auto[1]
  if (st$cell_width == 0 && !is.null(width_cm) && is.finite(width_cm)) {
    # automatic cells: as wide as the space available (0.3 to 6 cm)
    fixed <- 0.8 + dw + (if (length(levs_r) > 0) 0.5 else 0) + row_lab + leg_w + gleg_w
    cw <- max(0.3, min(6, (width_cm - fixed) / nc))
  }
  ch <- if (st$cell_height > 0) {
    st$cell_height
  } else if (isTRUE(square)) {
    cw
  } else if (!is.null(height_ratio) && nr <= 30) {
    # automatic rows: height in proportion to the width of the columns
    max(cell_auto[2], min(2.5, cw * height_ratio))
  } else {
    cell_auto[2]
  }
  pick <- function(X, default) {
    if (is.null(X)) return(rep(default, nr * nc))
    v <- X[cbind(cells$i, cells$j)]
    v[is.na(v)] <- default
    v
  }
  cells <- expand.grid(i = seq_len(nr), j = seq_len(nc))
  cells$z <- M[cbind(cells$i, cells$j)]
  cells$label <- pick(labels, "")
  cells$star <- pick(stars, "")
  cells$cross <- pick(cross, FALSE)
  cells$blank <- pick(blank, FALSE)
  cells$x <- cells$j
  cells$y <- nr + 1 - cells$i
  cells <- cells[!is.na(cells$z), , drop = FALSE]
  cells$fill <- pmax(fill_limits[1], pmin(fill_limits[2], cells$z))
  cells$fill[cells$blank] <- NA_real_

  bar_len <- if (vertical) min(6, max(2.5, nr * ch)) else min(6, max(2.5, nc * cw))

  border <- if (st$cell_border_lwd > 0) st$col_cell_border else NA
  heat <- ggplot2::ggplot(cells, ggplot2::aes(x, y)) +
    ggplot2::geom_tile(ggplot2::aes(fill = fill), width = 1, height = 1, colour = border,
                       linewidth = gg_lw(st$cell_border_lwd)) +
    ggplot2::scale_fill_gradientn(
      colours = MULTI_DIVERGING_PALETTE, limits = fill_limits, na.value = st$bg, name = fill_title,
      guide = ggplot2::guide_colourbar(
        title.position = "top",
        barheight = grid::unit(if (vertical) bar_len else 0.45, "cm"),
        barwidth = grid::unit(if (vertical) 0.45 else bar_len, "cm")
      )
    ) +
    ggplot2::scale_x_continuous(breaks = seq_len(nc), labels = colnames(M), limits = c(0.5, nc + 0.5),
                                expand = c(0, 0)) +
    ggplot2::scale_y_continuous(breaks = nr + 1 - seq_len(nr), labels = rownames(M), limits = c(0.5, nr + 0.5),
                                expand = c(0, 0), position = row_side) +
    ggplot2::labs(x = NULL, y = NULL) +
    ggplot2::theme_minimal(base_family = st$font) +
    ggplot2::theme(
      panel.grid = ggplot2::element_blank(),
      panel.background = ggplot2::element_rect(fill = st$bg, colour = NA),
      axis.ticks = ggplot2::element_blank(),
      axis.text.x = ggplot2::element_text(
        size = col_pt, colour = st$col_axis_text, angle = st$x_angle,
        hjust = if (st$x_angle == 0) 0.5 else 1, vjust = if (st$x_angle == 90) 0.5 else 1,
        margin = ggplot2::margin(t = 3)
      ),
      axis.text.y = ggplot2::element_text(size = row_pt, colour = st$col_axis_text,
                                          margin = ggplot2::margin(l = 3, r = 3)),
      legend.position = if (pos == "none") "none" else pos,
      legend.title = ggplot2::element_text(size = legt_pt, colour = st$col_legend_title),
      legend.text = ggplot2::element_text(size = leg_pt, colour = st$col_axis_text),
      plot.background = ggplot2::element_rect(fill = st$bg, colour = NA),
      plot.margin = ggplot2::margin(0, 0, 0, 0)
    )
  # crosses drawn first, under the texts; lighter when a value is written
  # in the cell, so that the value stays readable
  crs <- cells[cells$cross, , drop = FALSE]
  if (nrow(crs) > 0) {
    has_text <- nzchar(crs$label)
    heat <- heat + ggplot2::geom_point(data = crs, ggplot2::aes(x, y), shape = 4,
                                       colour = if (any(has_text)) grDevices::adjustcolor(st$col_values, 0.35)
                                                else st$col_values,
                                       size = min(cw, ch) * 10 * 0.45, stroke = 0.6)
  }
  # values (above the stars when the cell has both) and stars
  lab <- cells[nzchar(cells$label), , drop = FALSE]
  if (nrow(lab) > 0) {
    lab$yv <- lab$y + ifelse(nzchar(lab$star), 0.14, 0)
    heat <- heat + ggplot2::geom_text(data = lab, ggplot2::aes(x, yv, label = label), lineheight = 0.8,
                                      size = gg_geom_text(st$size_values * 0.6), colour = st$col_values,
                                      family = st$font)
  }
  sta <- cells[nzchar(cells$star), , drop = FALSE]
  if (nrow(sta) > 0) {
    sta$ys <- sta$y - ifelse(nzchar(sta$label), 0.2, 0.08)
    heat <- heat + ggplot2::geom_text(data = sta, ggplot2::aes(x, ys, label = star),
                                      size = gg_geom_text(st$size_stars), colour = st$col_values,
                                      family = st$font)
  }

  # colored bands of the groups (rows or columns = individuals or groups)
  pal <- stats_cols(levs, st$colours)
  band_plot <- function(bd, horizontal) {
    p <- ggplot2::ggplot(bd, ggplot2::aes(x = x, y = y, fill = Group)) +
      ggplot2::geom_tile(width = 1, height = 1) +
      ggplot2::scale_fill_manual(values = stats::setNames(pal$fill, levs), guide = "none", drop = FALSE) +
      ggplot2::theme_void(base_family = st$font) +
      ggplot2::theme(
        legend.position = if (pos == "none") "none" else pos,
        legend.title = ggplot2::element_text(size = legt_pt, colour = st$col_legend_title),
        legend.text = ggplot2::element_text(size = leg_pt, colour = st$col_axis_text),
        plot.background = ggplot2::element_rect(fill = st$bg, colour = NA),
        plot.margin = if (horizontal) ggplot2::margin(1, 0, 1, 0) else ggplot2::margin(0, 1, 0, 1)
      )
    if (horizontal) {
      p + ggplot2::scale_x_continuous(limits = c(0.5, nc + 0.5), expand = c(0, 0)) +
        ggplot2::scale_y_continuous(expand = c(0, 0))
    } else {
      p + ggplot2::scale_y_continuous(limits = c(0.5, nr + 0.5), expand = c(0, 0)) +
        ggplot2::scale_x_continuous(expand = c(0, 0))
    }
  }
  band <- if (length(levs_r) > 0) {
    band_plot(data.frame(x = 1, y = nr + 1 - seq_len(nr), Group = factor(row_groups, levels = levs)), FALSE)
  }
  cband <- if (length(levs_c) > 0) {
    band_plot(data.frame(x = seq_len(nc), y = 1, Group = factor(col_groups, levels = levs)), TRUE)
  }

  top <- if (show_top) multi_dendro_plot(col_tree, nc, "top", st) else patchwork::plot_spacer()
  left <- if (show_left) multi_dendro_plot(row_tree, nr, "left", st) else patchwork::plot_spacer()
  bw <- if (is.null(band)) 0 else max(0.3, min(0.6, cw * 0.5))
  bh <- if (is.null(cband)) 0 else max(0.3, min(0.6, ch * 0.5))
  sp <- function() patchwork::plot_spacer()
  # grid of the figure: dendrogram of the columns, band of the columns,
  # cells; dendrogram of the rows and band of the rows on the left
  widths <- c(dw, if (!is.null(band)) bw, nc * cw)
  heights <- c(dh, if (!is.null(cband)) bh, nr * ch)
  plots <- c(list(sp()), if (!is.null(band)) list(sp()), list(top))
  if (!is.null(cband)) plots <- c(plots, list(sp()), if (!is.null(band)) list(sp()), list(cband))
  plots <- c(plots, list(left), if (!is.null(band)) list(band), list(heat))

  ttl <- gg_title(title)
  fig <- patchwork::wrap_plots(plots, ncol = length(widths), byrow = TRUE, widths = widths,
                               heights = heights, guides = "collect") &
    ggplot2::theme(legend.position = if (pos == "none") "none" else pos)

  # legend of the groups, drawn as a small plot placed on its own side
  gleg_len <- 0
  if (show_gleg) {
    tpt <- legt_pt / ggplot2::.pt
    lpt <- leg_pt / ggplot2::.pt
    base <- ggplot2::ggplot() + ggplot2::theme_void(base_family = st$font) +
      ggplot2::scale_fill_manual(values = stats::setNames(pal$fill, levs), guide = "none") +
      ggplot2::theme(plot.background = ggplot2::element_rect(fill = st$bg, colour = NA),
                     plot.margin = ggplot2::margin(0, 0, 0, 0))
    if (gleg_side) {
      # one group per line (units: cm horizontally, lines vertically)
      d <- data.frame(k = seq_along(levs), lev = factor(levs, levels = levs))
      gleg <- base +
        ggplot2::geom_tile(data = d, ggplot2::aes(x = 0.4, y = -k, fill = lev), width = 0.5, height = 0.7) +
        ggplot2::geom_text(data = d, ggplot2::aes(x = 0.85, y = -k, label = lev), hjust = 0, size = lpt,
                           colour = st$col_axis_text, family = st$font) +
        ggplot2::annotate("text", x = 0.15, y = 0.3, label = st$group_legend_title, hjust = 0, size = tpt,
                          fontface = "bold", colour = st$col_legend_title, family = st$font) +
        ggplot2::scale_x_continuous(limits = c(0, gleg_w), expand = c(0, 0)) +
        ggplot2::scale_y_continuous(limits = c(-(length(levs) + 0.6), 0.9), expand = c(0, 0))
      gleg_len <- (length(levs) + 1.5) * 1.6 * multi_line_cm(leg_pt)
      col <- patchwork::wrap_plots(patchwork::plot_spacer(), gleg, patchwork::plot_spacer(), ncol = 1,
                                   heights = grid::unit(c(1, gleg_len, 1), c("null", "cm", "null")))
      parts <- if (gpos == "right") list(fig, col) else list(col, fig)
      w_u <- if (gpos == "right") grid::unit(c(1, gleg_w), c("null", "cm")) else grid::unit(c(gleg_w, 1), c("cm", "null"))
      fig <- patchwork::wrap_plots(parts, nrow = 1, widths = w_u)
    } else {
      # groups side by side (units: cm)
      tw <- multi_text_cm(nchar(st$group_legend_title), legt_pt) + 0.4
      iw <- 0.9 + multi_text_cm(nchar(levs), leg_pt) + 0.4
      start <- tw + c(0, cumsum(iw))[seq_along(levs)]
      gleg_len <- tw + sum(iw)
      d <- data.frame(x = start + 0.3, lx = start + 0.7, lev = factor(levs, levels = levs))
      gleg <- base +
        ggplot2::geom_tile(data = d, ggplot2::aes(x = x, y = 0.5, fill = lev), width = 0.5, height = 0.5) +
        ggplot2::geom_text(data = d, ggplot2::aes(x = lx, y = 0.5, label = lev), hjust = 0, size = lpt,
                           colour = st$col_axis_text, family = st$font) +
        ggplot2::annotate("text", x = 0, y = 0.5, label = st$group_legend_title, hjust = 0, size = tpt,
                          fontface = "bold", colour = st$col_legend_title, family = st$font) +
        ggplot2::scale_x_continuous(limits = c(0, gleg_len), expand = c(0, 0)) +
        ggplot2::scale_y_continuous(limits = c(0, 1), expand = c(0, 0))
      row <- patchwork::wrap_plots(patchwork::plot_spacer(), gleg, patchwork::plot_spacer(), nrow = 1,
                                   widths = grid::unit(c(1, gleg_len, 1), c("null", "cm", "null")))
      parts <- if (gpos == "bottom") list(fig, row) else list(row, fig)
      h_u <- if (gpos == "bottom") grid::unit(c(1, gleg_h), c("null", "cm")) else grid::unit(c(gleg_h, 1), c("cm", "null"))
      fig <- patchwork::wrap_plots(parts, ncol = 1, heights = h_u)
    }
  }
  fig <- fig +
    patchwork::plot_annotation(
      title = ttl,
      theme = ggplot2::theme(
        plot.title = ggplot2::element_text(size = gg_text(st$size_title), colour = st$col_title, hjust = 0.5,
                                           face = if (isTRUE(st$bold_title)) "bold" else "plain",
                                           family = st$font, margin = ggplot2::margin(b = 6)),
        plot.background = ggplot2::element_rect(fill = st$bg, colour = NA),
        plot.margin = ggplot2::margin(10, 10, 10, 10),
        legend.position = if (pos == "none") "none" else pos
      )
    )

  # size of the figure (cm): cells, dendrograms, names, title, legends
  n_col <- max(nchar(colnames(M)), 1)
  col_lab <- switch(
    as.character(st$x_angle),
    "90" = multi_text_cm(n_col, col_pt) + 0.4,
    "45" = 0.72 * multi_text_cm(n_col, col_pt) + multi_line_cm(col_pt) + 0.4,
    1.4 * multi_line_cm(col_pt) + 0.3
  )
  title_h <- if (is.null(ttl)) 0 else 1.9 * multi_line_cm(gg_text(st$size_title))
  leg_h <- if (pos %in% c("top", "bottom")) 0.45 + 1.6 * multi_line_cm(leg_pt) + 1.5 * multi_line_cm(legt_pt) + 0.6 else 0
  key_h <- if (vertical) bar_len + 1.5 * multi_line_cm(legt_pt) + 0.8 else 0
  W <- 0.8 + dw + bw + nc * cw + row_lab + leg_w + gleg_w
  W <- max(W, multi_text_cm(nchar(if (is.null(ttl)) "" else ttl), gg_text(st$size_title)) + 1,
           if (show_gleg && !gleg_side) gleg_len + 1 else 0)
  H <- 0.8 + title_h + gleg_h + max(dh + bh + nr * ch + col_lab + leg_h, key_h, if (gleg_side) gleg_len else 0)
  out <- beatox_plot(fig, NULL)
  out$size <- c(W, H) / 2.54
  invisible(out)
}


## Heatmap --------------------------------------------------------------------

#   values : "means" (mean z-score of each group) or "individuals"
multi_heatmap_matrix <- function(m, values = "means") {
  if (identical(values, "individuals")) {
    M <- m$Z
    rownames(M) <- make.unique(paste0(m$samples, " (", m$groups, ")"))
    attr(M, "groups") <- m$groups
  } else {
    M <- do.call(rbind, lapply(levels(m$groups), function(g) colMeans(m$Z[m$groups == g, , drop = FALSE])))
    rownames(M) <- levels(m$groups)
  }
  M
}

multi_hclust <- function(M, method = "ward.D2", distance = "euclidean") {
  if (nrow(M) < 3) return(NULL)
  d <- if (distance == "correlation") stats::as.dist(1 - stats::cor(t(M))) else stats::dist(M)
  if (any(!is.finite(d))) return(NULL)
  stats::hclust(d, method = method)
}

# Heatmap with the dendrograms of the groups or individuals and of the
# variables, drawn by multi_matrix_figure(). The group of each group or
# individual is shown by a colored band (colors of the groups).
#   M            : rows = groups or individuals, columns = variables
#   cluster_rows : dendrogram of the groups / individuals
#   cluster_cols : dendrogram of the variables
#   orientation  : "horizontal" (variables in columns) or "vertical"
#                  (variables in rows)
#   width_cm     : width available (automatic cells fill it)
multi_plot_heatmap <- function(M, cluster_rows = TRUE, cluster_cols = TRUE, method = "ward.D2",
                               distance = "euclidean", show_values = TRUE, style = list(), title = NULL,
                               row_groups = NULL, orientation = c("horizontal", "vertical"), width_cm = NULL) {
  orientation <- match.arg(orientation)
  st <- graph_style_complete(style)
  # color key on the right unless another position is chosen; horizontal
  # column names
  if (is.null(style$legend_pos)) st$legend_pos <- "right"
  if (is.null(style$x_angle)) st$x_angle <- 0
  if (is.null(style$size_values)) st$size_values <- 2
  M <- as.matrix(M)
  attr(M, "groups") <- NULL
  # clustering of the groups / individuals and of the variables (same
  # trees whatever the orientation)
  h_obs <- if (isTRUE(cluster_rows)) multi_hclust(M, method, distance) else NULL
  h_var <- if (isTRUE(cluster_cols)) multi_hclust(t(M), method, distance) else NULL
  vertical <- identical(orientation, "vertical")
  if (vertical) M <- t(M)
  hr <- if (vertical) h_var else h_obs
  hc <- if (vertical) h_obs else h_var
  ro <- if (is.null(hr)) seq_len(nrow(M)) else hr$order
  co <- if (is.null(hc)) seq_len(ncol(M)) else hc$order
  Mo <- M[ro, co, drop = FALSE]
  nr <- nrow(Mo)
  nc <- ncol(Mo)
  lim <- max(1, ceiling(max(abs(M), na.rm = TRUE) * 2) / 2)
  # values written in the cells (automatic cells: up to 30 rows and 30
  # columns)
  lab <- NULL
  if (isTRUE(show_values) && ((nr <= 30 && nc <= 30) || (st$cell_height > 0 && st$cell_width > 0))) {
    lab <- matrix(formatC(Mo, format = "f", digits = st$cell_digits), nr, nc)
    lab[is.na(Mo)] <- ""
  }
  cell_auto <- c(max(0.5, min(1.5, 18 / nc)), if (nr > 30) 0.35 else max(0.45, min(1.2, 12 / nr)))
  # colored band of the groups: option of the graph editor (hidden by default)
  # (groups in the order of the table, so that each keeps its color)
  grp <- if (is.null(row_groups) || !isTRUE(st$group_band)) {
    NULL
  } else if (is.factor(row_groups)) {
    row_groups
  } else {
    factor(row_groups, levels = unique(row_groups))
  }
  multi_matrix_figure(
    Mo, st, fill_limits = c(-lim, lim), fill_title = st$key_title, labels = lab,
    row_tree = hr, col_tree = hc,
    row_groups = if (!is.null(grp) && !vertical) grp[ro],
    col_groups = if (!is.null(grp) && vertical) grp[co],
    cell_auto = cell_auto, width_cm = width_cm, height_ratio = 0.6,
    title = graph_text(title, "Heatmap of the standardized values (z-scores)")
  )
}


## PERMANOVA -----------------------------------------------------------------
# Euclidean distances between the individuals (on the standardized
# variables by default). Pseudo-F = [SS_A / (a - 1)] / [SS_W / (N - a)],
# SS_T = (1/N) sum d_ij^2 and SS_W = sum_g (1/n_g) sum_{i,j in g} d_ij^2
# (Anderson, 2001); p-value from permutations of the groups.

multi_permanova_F <- function(D2, g) {
  N <- length(g)
  levs <- levels(g)
  a <- length(levs)
  sst <- sum(D2[upper.tri(D2)]) / N
  ssw <- 0
  for (l in levs) {
    i <- which(g == l)
    if (length(i) > 1) ssw <- ssw + sum(D2[i, i][upper.tri(D2[i, i])]) / length(i)
  }
  ssa <- sst - ssw
  c(F = (ssa / (a - 1)) / (ssw / (N - a)), SSA = ssa, SSW = ssw, SST = sst)
}

multi_permanova_test <- function(Z, g, permutations = 999, seed = 1) {
  g <- droplevels(factor(g))
  D2 <- as.matrix(stats::dist(Z))^2
  obs <- multi_permanova_F(D2, g)
  perm <- stats_with_seed(seed, vapply(seq_len(permutations), function(i) {
    multi_permanova_F(D2, g[sample.int(length(g))])[["F"]]
  }, numeric(1)))
  p <- (sum(perm >= obs[["F"]] - 1e-12) + 1) / (permutations + 1)
  list(F = obs[["F"]], SSA = obs[["SSA"]], SSW = obs[["SSW"]], SST = obs[["SST"]],
       R2 = obs[["SSA"]] / obs[["SST"]], df1 = nlevels(g) - 1, df2 = length(g) - nlevels(g), p = p)
}

# Distances of the individuals to the centroid of their group (Euclidean
# space: the centroid is the mean of the group) and PERMDISP test.
multi_permdisp <- function(Z, g, permutations = 999, seed = 1) {
  g <- droplevels(factor(g))
  cen <- do.call(rbind, lapply(levels(g), function(l) colMeans(Z[g == l, , drop = FALSE])))
  rownames(cen) <- levels(g)
  dist_c <- sqrt(rowSums((Z - cen[as.character(g), , drop = FALSE])^2))
  f_of <- function(z, gg) {
    fit <- stats::anova(stats::lm(z ~ gg))
    fit$`F value`[1]
  }
  F_obs <- f_of(dist_c, g)
  # permutation of the residuals of the distances (Anderson, 2006)
  res <- dist_c - stats::ave(dist_c, g)
  fitted <- dist_c - res
  perm <- stats_with_seed(seed, vapply(seq_len(permutations), function(i) {
    f_of(fitted + res[sample.int(length(res))], g)
  }, numeric(1)))
  p <- (sum(perm >= F_obs - 1e-12) + 1) / (permutations + 1)
  list(distances = dist_c, F = F_obs, df1 = nlevels(g) - 1, df2 = length(g) - nlevels(g), p = p,
       mean_distance = tapply(dist_c, g, mean))
}

#   comparisons : "all" or "reference"
multi_permanova <- function(m, permutations = 999, comparisons = "all", reference = NULL,
                            p_adjust = "holm", alpha = 0.05) {
  g <- m$groups
  levs <- levels(g)
  if (length(levs) < 2) stop("At least two groups are needed.", call. = FALSE)
  if (any(table(g) < 2)) stop("At least two individuals per group are needed.", call. = FALSE)
  glob <- multi_permanova_test(m$Z, g, permutations)
  global <- data.frame(
    Test = "PERMANOVA (Euclidean distances)",
    `df (groups)` = glob$df1, `df (residuals)` = glob$df2,
    `SS (groups)` = glob$SSA, `SS (residuals)` = glob$SSW, `SS (total)` = glob$SST,
    `Pseudo-F` = glob$F, R2 = glob$R2, `p value` = glob$p,
    Permutations = permutations,
    check.names = FALSE
  )
  names(global)[names(global) == "R2"] <- "R\u00b2"
  global$Significance <- stats_stars(global$`p value`, alpha)
  pairs <- uni_pairs(levs, comparisons, reference)
  pw <- do.call(rbind, lapply(seq_len(nrow(pairs)), function(k) {
    sel <- g %in% c(pairs$Group_1[k], pairs$Group_2[k])
    t <- multi_permanova_test(m$Z[sel, , drop = FALSE], g[sel], permutations, seed = k + 1)
    data.frame(Group_1 = pairs$Group_1[k], Group_2 = pairs$Group_2[k],
               `Pseudo-F` = t$F, R2 = t$R2, `p value` = t$p, check.names = FALSE, stringsAsFactors = FALSE)
  }))
  names(pw)[names(pw) == "R2"] <- "R\u00b2"
  pw$`Adjusted p value` <- stats::p.adjust(pw$`p value`, method = p_adjust)
  pw$Significance <- stats_stars(pw$`Adjusted p value`, alpha)
  pw$`Significant difference` <- ifelse(pw$`Adjusted p value` < alpha, "Yes", "No")
  disp <- multi_permdisp(m$Z, g, permutations)
  permdisp <- data.frame(
    Test = "PERMDISP (distances to the group centroids)",
    F = disp$F, `df (groups)` = disp$df1, `df (residuals)` = disp$df2, `p value` = disp$p,
    check.names = FALSE
  )
  permdisp$Significance <- stats_stars(permdisp$`p value`, alpha)
  list(global = global, pairwise = pw, permdisp = permdisp, distances = disp$distances,
       groups = g, samples = m$samples, alpha = alpha, comparisons = comparisons, reference = reference,
       permutations = permutations, p_adjust = p_adjust)
}

# Graph of the distances to the group centroids (PERMDISP), drawn with the
# graph of the groups.
multi_permdisp_spec <- function(pm) {
  d <- data.frame(Sample = pm$samples, Condition = pm$groups, Value = pm$distances)
  est <- do.call(rbind, lapply(levels(pm$groups), function(l) {
    x <- d$Value[d$Condition == l]
    h <- if (length(x) > 1) stats::qt(0.975, length(x) - 1) * stats::sd(x) / sqrt(length(x)) else NA_real_
    data.frame(estimate = mean(x), lower = mean(x) - h, upper = mean(x) + h)
  }))
  group_graph_spec(
    d, est, annotation = list(type = "none"),
    title = "Multivariate dispersion of the groups (PERMDISP)",
    subtitle = paste0("PERMDISP: F = ", stats_fmt(pm$permdisp$F), ", ", stats_p_text(pm$permdisp$`p value`)),
    y_label = "Distance to the group centroid", x_label = "Group"
  )
}
