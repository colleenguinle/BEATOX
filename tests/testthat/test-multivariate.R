# Multivariate analyses module ===============================================

multi_example <- function() {
  stats_prepare_data(stats_read_table(beatox_example_file(EXAMPLE_SETTINGS$stats_file), "x.csv"))
}

test_that("data matrix: missing values and standardization", {
  imp <- multi_example()
  d <- imp$data
  d[[imp$variables[1]]][1:2] <- NA
  m <- multi_matrix(d, imp$variables, missing = "mean")
  expect_equal(nrow(m$Z), nrow(d))
  expect_equal(unname(round(colMeans(m$Z), 10)), rep(0, ncol(m$Z)))
  m2 <- multi_matrix(d, imp$variables, missing = "complete")
  # the example table already has missing values: count all incomplete rows
  n_incomplete <- sum(!stats::complete.cases(d[, imp$variables]))
  expect_gte(n_incomplete, 2)
  expect_equal(nrow(m2$Z), nrow(d) - n_incomplete)
  expect_match(multi_missing_text(m2), paste0(n_incomplete, " individual"))
})

test_that("PCA matches prcomp and the graphs are drawn", {
  imp <- multi_example()
  m <- multi_matrix(imp$data, imp$variables)
  pca <- multi_pca(m)
  ref <- prcomp(m$X, scale. = TRUE)
  expect_equal(pca$eigen$Eigenvalue, ref$sdev^2, tolerance = 1e-8)
  expect_equal(sum(pca$var_pct), 100)
  f <- tempfile(fileext = ".png")
  grDevices::png(f, width = 900, height = 700)
  on.exit(grDevices::dev.off())
  expect_no_error(multi_plot_pca_scores(pca, ellipse = "data", labels = TRUE, style = list(legend_pos = "right")))
  expect_no_error(multi_plot_pca_scores(pca, axes = c(1, 3), ellipse = "confidence"))
  expect_no_error(multi_plot_pca_variables(pca))
  expect_no_error(multi_plot_scree(pca))
})

test_that("correlations, heatmap and PERMANOVA", {
  imp <- multi_example()
  cr <- multi_correlations(imp$data, imp$variables, method = "pearson", p_adjust = "none")
  v <- imp$variables[1:2]
  ok <- stats::complete.cases(imp$data[, v])
  expect_equal(cr$r[v[1], v[2]], cor(imp$data[[v[1]]][ok], imp$data[[v[2]]][ok]))
  m <- multi_matrix(imp$data, imp$variables)
  M <- multi_heatmap_matrix(m, "means")
  expect_equal(dim(M), c(nlevels(m$groups), ncol(m$Z)))
  pm <- multi_permanova(m, permutations = 99)
  expect_true(pm$global$`p value` > 0 && pm$global$`p value` <= 1)
  expect_equal(pm$global$`R²`, pm$global$`SS (groups)` / pm$global$`SS (total)`)
  # pseudo-F with 2 groups and 1 variable = F of the one-way ANOVA
  z <- matrix(c(1, 2, 3, 6, 7, 9), ncol = 1)
  g <- factor(rep(c("a", "b"), each = 3))
  t <- multi_permanova_test(z, g, 9)
  expect_equal(t$F, anova(lm(z[, 1] ~ g))$`F value`[1])
  f <- tempfile(fileext = ".png")
  grDevices::png(f, width = 900, height = 700)
  on.exit(grDevices::dev.off())
  expect_no_error(multi_plot_correlations(cr))
  expect_no_error(multi_plot_heatmap(M))
  expect_no_error(multi_plot_heatmap(multi_heatmap_matrix(m, "individuals"), cluster_cols = FALSE))
  expect_no_error(group_graph_draw(multi_permdisp_spec(pm), type = "box"))
})

test_that("IBR-T from the univariate tests, and original IBR", {
  imp <- multi_example()
  ref <- levels(imp$data$Condition)[1]
  res <- ibrt_results_univariate(imp$data, imp$variables, ref)
  x <- ibrt_calculate(res, ref, 0.05)
  expect_true(all(x$ibrt$`IBR-T` >= 0))
  o <- ibr_original(imp$data, imp$variables)
  S <- o$values$S
  expect_true(all(S >= 0))
  # mean area over the orders = exact formula
  g1 <- o$values[o$values$Group == o$groups[1], ]
  s <- g1$S
  n <- length(s)
  perms <- replicate(2000, {
    p <- sample(s)
    sum(p * c(p[-1], p[1]))
  })
  expect_equal(o$ibr$`IBR (mean over the orders of the variables)`[1], sin(2 * pi / n) / 2 * mean(perms), tolerance = 0.05)
  f <- tempfile(fileext = ".png")
  grDevices::png(f, width = 900, height = 900)
  on.exit(grDevices::dev.off())
  expect_no_error(ibr_plot_original(o))
  expect_no_error(ibrt_plot_stars(x, style = list(size_title = 2)))
  # legend below (default), on the right, on the left or none
  for (pos in c("bottom", "right", "left", "none")) {
    expect_no_error(ibr_plot_original(o, style = list(legend_pos = pos)))
    expect_no_error(ibrt_plot_stars(x, style = list(legend_pos = pos, col_axis_text = "#FF0000")))
  }
})

test_that("beatox_multivariate() and its R code", {
  f <- beatox_example_file(EXAMPLE_SETTINGS$stats_file)
  out <- beatox_multivariate(f, permutations = 99)
  expect_true(all(c("pca", "correlations", "permanova", "index") %in% names(out)))
  expect_true("ibr" %in% names(out$index))
  code <- rcode_multivariate(list(file = "x.csv", variables = c("A", "B"), positive_only = TRUE, missing = "mean",
                                  scale = TRUE, reference = "Control", source = "univariate", alpha = 0.05,
                                  permutations = 999), example = FALSE)
  expect_match(code, "beatox_multivariate(", fixed = TRUE)
})

test_that("the module server runs in example mode", {
  # testServer() evaluates the code in the frame of the server function itself:
  # example = TRUE is set as the default of a copy of the function
  srv <- multi_server
  formals(srv)$example <- TRUE
  shiny::testServer(srv, {
    imp <- multi_imported()
    session$setInputs(multi_variables = imp$variables, multi_missing = "median",
                      multi_cor_method = "spearman", multi_cor_adjust = "holm", multi_cor_group = "")
    expect_true(sum(multi_pca_res()$var_pct) > 99.99)
    expect_true(nrow(multi_cor_res()$table) > 0)
    session$setInputs(multi_ibr_reference = levels(imp$data$Condition)[1], multi_ibr_source = "univariate",
                      multi_ibr_alpha = "0.05", multi_ibr_calculate = 1)
    expect_equal(multi_ibr_result()$mode, "ibrt")
  })
})

test_that("imputation, scaling and log options", {
  imp <- multi_example()
  d <- imp$data
  v <- imp$variables
  d[[v[1]]][1] <- NA
  m <- multi_matrix(d, v, missing = "median", log = TRUE)
  x <- log10(median(imp$data[[v[1]]][-1], na.rm = TRUE))
  expect_equal(unname(m$X[1, 1]), x)
  expect_equal(unname(apply(m$Z, 2, sd)), rep(1, ncol(m$Z)), tolerance = 1e-8)
  expect_match(multi_missing_text(m), "median")
  expect_match(multi_data_text(m), "log10")
  sk <- multi_skewness(imp$data, v)
  expect_equal(nrow(sk), length(v))
  expect_true(all(sk$`log10 recommended` %in% c("Yes", "No", "Not possible (values <= 0)")))
  cr <- multi_correlations(imp$data, v, group = levels(imp$data$Condition)[1:2])
  expect_match(cr$group, ",")
  f <- tempfile(fileext = ".png")
  grDevices::png(f, width = 900, height = 700)
  on.exit(grDevices::dev.off())
  for (ins in c("stars", "cross", "blank", "none")) expect_no_error(multi_plot_correlations(cr, insig = ins))
  expect_no_error(multi_plot_correlations(cr, layout = "lower", order = "table", show_values = TRUE))
  # the size of the figure follows the size of the cells
  f1 <- build_only(multi_plot_correlations(cr, style = list(cell_width = 1, cell_height = 1)))
  f2 <- build_only(multi_plot_correlations(cr, style = list(cell_width = 2, cell_height = 2)))
  expect_length(f1$size, 2)
  expect_true(all(f2$size > f1$size))
  M <- multi_heatmap_matrix(multi_matrix(imp$data, v), "individuals")
  expect_no_error(multi_plot_heatmap(M, row_groups = attr(M, "groups"), style = list(legend_pos = "bottom")))
  expect_no_error(multi_plot_heatmap(M, style = list(dendro_row_size = 0, dendro_col_size = 1, cell_border_lwd = 0)))
})

test_that("non-significant correlations left blank have no coefficient", {
  imp <- multi_example()
  cr <- multi_correlations(imp$data, imp$variables)
  f <- build_only(multi_plot_correlations(cr, insig = "blank", show_values = TRUE))
  cells <- f$plot[[length(f$plot)]]$data
  expect_true(any(cells$blank))
  expect_true(all(cells$label[cells$blank] == ""))
})

test_that("the confidence ellipse of the centroid uses the Hotelling T2 radius", {
  imp <- multi_example()
  pca <- multi_pca(multi_matrix(imp$data, imp$variables))
  f <- build_only(multi_plot_pca_scores(pca, ellipse = "confidence"))
  g <- levels(pca$groups)[1]
  P <- pca$scores[pca$groups == g, 1:2]
  n <- nrow(P)
  r <- sqrt(2 * (n - 1) / (n * (n - 2)) * stats::qf(0.95, 2, n - 2))
  e <- multi_ellipse(colMeans(P), stats::cov(P), r)
  ell <- f$plot$layers[[which(vapply(f$plot$layers, function(l) inherits(l$geom, "GeomPolygon"), TRUE))[1]]]$data
  ell <- ell[ell$Condition == g, ]
  expect_equal(unname(as.matrix(ell[, c("PCx", "PCy")])), unname(e), tolerance = 1e-8)
})

test_that("default angle of the column names of the matrix figures", {
  imp <- multi_example()
  cr <- multi_correlations(imp$data, imp$variables)
  f <- build_only(multi_plot_correlations(cr))
  expect_equal(f$plot[[4]]$theme$axis.text.x$angle, 90)
  m <- multi_matrix(imp$data, imp$variables)
  # heatmap: horizontal column names by default
  h <- build_only(multi_plot_heatmap(multi_heatmap_matrix(m, "means")))
  expect_equal(h$plot[[4]]$theme$axis.text.x$angle, 0)
  f0 <- build_only(multi_plot_correlations(cr, style = list(x_angle = 45)))
  expect_equal(f0$plot[[4]]$theme$axis.text.x$angle, 45)
})

test_that("groups included, orientation and dendrograms of the multivariate tabs", {
  srv <- multi_server
  formals(srv)$example <- TRUE
  shiny::testServer(srv, {
    groups <- levels(multi_imported()$data$Condition)
    session$setInputs(multi_variables = multi_imported()$variables, multi_missing = "median", multi_log = FALSE,
                      multi_pca_group = groups[1:2], multi_heat_group = groups[2:3])
    expect_setequal(levels(multi_mat_pca()$groups), groups[1:2])
    expect_setequal(levels(droplevels(multi_mat_heat()$groups)), groups[2:3])
    expect_equal(nrow(multi_mat()$Z), nrow(multi_imported()$data))
    expect_equal(nrow(multi_pca_res()$scores), sum(multi_imported()$data$Condition %in% groups[1:2]))
    session$setInputs(multi_heat_values = "means", multi_heat_orientation = "vertical",
                      multi_heat_cluster_rows = FALSE, multi_heat_cluster_cols = TRUE,
                      multi_heat_show_values = TRUE, multi_heat_method = "ward.D2", multi_heat_distance = "euclidean")
    expect_equal(nrow(multi_heat_matrix()), 2)
    expect_no_error(output$multi_heat_plot)
    session$setInputs(multi_heat_values = "individuals", multi_heat_orientation = "horizontal",
                      multi_heat_cluster_rows = TRUE)
    expect_no_error(output$multi_heat_plot)
  })
})

test_that("the heatmap can be vertical, with the band of the groups above the cells", {
  imp <- multi_example()
  m <- multi_matrix(imp$data, imp$variables)
  M <- multi_heatmap_matrix(m, "means")
  h <- build_only(multi_plot_heatmap(M, row_groups = rownames(M), orientation = "vertical",
                                     style = list(group_band = TRUE)))
  heat <- h$plot[[length(h$plot)]]
  # variables in rows, groups in columns
  expect_equal(nlevels(factor(heat$data$y)), ncol(M))
  expect_equal(nlevels(factor(heat$data$x)), nrow(M))
  # no dendrogram: spacers only
  h0 <- build_only(multi_plot_heatmap(M, cluster_rows = FALSE, cluster_cols = FALSE))
  expect_true(all(vapply(h0$plot$patches$plots[1:3], function(p) inherits(p, "spacer"), logical(1))))
  # automatic cells fill the width available
  cr <- multi_correlations(imp$data, imp$variables)
  w <- build_only(multi_plot_correlations(cr, width_cm = 30))$size[1] * 2.54
  expect_true(abs(w - 30) < 1.5)
})

test_that("the original IBR reproduces the worked example of Beliaeff and Burgeot (2002)", {
  # Table 1 (mussels, Baltic Sea): 18 station-surveys; Table 3: station W3
  # in March 1995, AChE inhibited: S = 1.13, 1.50, 1.39, 2.21; IBR = 4.68
  # (the article computes from rounded means and SDs)
  tab <- read.table(text = "
    M95K0 11.7 47.1 156.7 476.8
    M95K2 11.8 48.6 162.0 470.9
    M95W2 11.2 51.2 165.2 458.6
    M95W3 11.0 55.4 176.3 435.8
    M95P2 13.6 56.3 168.4 434.7
    M95P4 12.1 49.4 126.8 171.6
    O95K0 7.1 70.3 159.8 201.6
    O95K2 13.2 101.7 265.3 203.2
    O95W2 6.6 82.7 227.8 124.0
    O95W3 9.7 89.9 225.0 124.2
    O95P2 7.8 69.5 218.9 141.4
    O95P4 7.7 86.2 180.9 137.9
    N96K0 7.9 18.3 164.0 317.8
    N96K2 6.5 26.4 187.7 371.5
    N96W2 9.2 27.9 148.8 283.9
    N96W3 11.4 26.6 151.7 288.2
    N96P2 11.6 34.1 167.4 546.5
    N96P4 9.1 31.6 134.5 265.1", col.names = c("Condition", "AChE", "CAT", "GSTdg", "GSTg"))
  tab$Condition <- factor(tab$Condition, levels = tab$Condition)
  o <- ibr_original(tab, c("AChE", "CAT", "GSTdg", "GSTg"), inhibited = "AChE")
  w3 <- o$values[o$values$Group == "M95W3", ]
  expect_equal(w3$S, c(1.13, 1.50, 1.39, 2.21), tolerance = 0.01)
  expect_equal(o$ibr$IBR[o$ibr$Group == "M95W3"], 4.68, tolerance = 0.005)
  expect_equal(w3$Z[w3$Variable == "AChE"], -w3$Y[w3$Variable == "AChE"])
})

test_that("band and legend of the groups of the heatmap: hidden by default, own position", {
  imp <- multi_example()
  m <- multi_matrix(imp$data, imp$variables)
  M <- multi_heatmap_matrix(m, "individuals")
  g <- attr(M, "groups")
  h0 <- build_only(multi_plot_heatmap(M, row_groups = g))
  expect_equal(length(h0$plot$patches$plots), 3)  # no band: 2 x 2 grid
  for (gp in c("none", "right", "left", "bottom", "top")) {
    h <- build_only(multi_plot_heatmap(M, row_groups = g, width_cm = 30,
                                       style = list(group_band = TRUE, group_legend_pos = gp, legend_pos = "right")))
    f <- tempfile(fileext = ".png")
    grDevices::png(f, width = h$size[1] * 72, height = h$size[2] * 72)
    expect_no_error(print(h$plot))
    grDevices::dev.off()
  }
  # rows = group means: groups in the order of the table (colors kept)
  Mm <- multi_heatmap_matrix(m, "means")
  hb <- build_only(multi_plot_heatmap(Mm, row_groups = rownames(Mm), cluster_rows = FALSE,
                                      style = list(group_band = TRUE)))
  band <- Filter(function(p) is.data.frame(p$data) && "Group" %in% names(p$data), hb$plot$patches$plots)[[1]]
  expect_equal(levels(band$data$Group), levels(m$groups))
  # automatic rows: higher with few rows (groups) than the default minimum
  hm <- build_only(multi_plot_heatmap(multi_heatmap_matrix(m, "means"), width_cm = 30))
  expect_gt(hm$size[2] * 2.54, 8)
})

test_that("the stars of the correlation matrix have their own size", {
  imp <- multi_example()
  cr <- multi_correlations(imp$data, imp$variables)
  f <- build_only(multi_plot_correlations(cr, show_values = TRUE, style = list(size_stars = 5)))
  heat <- f$plot[[4]]
  sizes <- vapply(heat$layers, function(l) if (inherits(l$geom, "GeomText")) as.numeric(l$aes_params$size) else NA_real_, 1)
  expect_true(gg_geom_text(5) %in% sizes)
  expect_true(gg_geom_text(MULTI_COR_TEXT[["values"]] * 0.6) %in% sizes)
})

test_that("the scale values of the star plots are written between the first two axes", {
  theta <- seq(90, 450, length.out = 5)[1:4] * pi / 180
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  graphics::plot.new()
  graphics::plot.window(c(-1.2, 1.2), c(-1.2, 1.2), asp = 1)
  expect_silent(star_scale_labels(theta, -2:2, (-2:2 + 2) / 4, 1, "black"))
})
