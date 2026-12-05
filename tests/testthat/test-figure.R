# Graph editor and figure composer ============================================

test_that("panel letters follow the chosen style", {
  expect_equal(figure_letter(2, "A"), "B")
  expect_equal(figure_letter(3, "(a)"), "(c)")
  expect_equal(figure_nrow(12, 3), 4L)
  lay <- figure_default_layout(c(A = "a", B = "b", C = "c", D = "d", E = "e"), per_row = 3)
  expect_equal(lay$Row, c(1, 1, 1, 2, 2))
  lay$Row <- c(2, 1, 1, 1, 2)
  lay$Position <- c(1, 2, 1, 3, 2)
  lay$Include[4] <- FALSE
  rows <- figure_rows(lay)
  expect_equal(rows, list(c(3L, 2L), c(1L, 5L)))
  cells <- figure_cells(rows)
  expect_equal(dim(cells), c(2L, 2L))
  sz <- figure_size(cells, 17)
  expect_equal(sz$height_cm, 17 * 16 / 20)
})

test_that("a figure of several panels is written in every format", {
  d <- data.frame(Sample = 1:12, Condition = factor(rep(c("A", "B", "C"), each = 4)),
                  X = c(1, 2, 1.5, 1.2, 3, 3.5, 2.8, 3.1, 5, 5.5, 4.8, 5.2))
  res <- uni_analyse(d, "X")
  sp <- uni_graph_spec(res)
  lim <- group_graph_draw(sp, limits_only = TRUE)
  expect_length(lim, 2)
  cells <- figure_cells(list(1:3, 4L))
  g <- build_only(group_graph_draw(sp, ylim = c(0, 10), style = list(theme = "classic", x_angle = 45),
                                   scale = figure_scale(cells, 17)))$plot
  fig <- figure_compose(rep(list(g), 4), cells, "A", 3, figure_scale(cells, 17))
  for (fmt in c("png", "tiff", "svg")) {
    if (fmt == "svg" && !capabilities("cairo")) next
    f <- tempfile(fileext = paste0(".", fmt))
    figure_write(f, fig, cells, width_cm = 17, dpi = 150, format = fmt)
    expect_true(file.exists(f) && file.size(f) > 0)
  }
})

test_that("the legend of a figure is shown once, and the height can be set", {
  d <- data.frame(Sample = 1:12, Condition = factor(rep(c("A", "B", "C"), each = 4)),
                  X = c(1, 2, 1.5, 1.2, 3, 3.5, 2.8, 3.1, 5, 5.5, 4.8, 5.2))
  sp <- uni_graph_spec(uni_analyse(d, "X"))
  cells <- figure_cells(list(1:3))
  g <- build_only(group_graph_draw(sp, style = list(legend_pos = "bottom")))$plot
  n_guides <- function(fig) {
    gt <- patchwork::patchworkGrob(fig)
    boxes <- grepl("^guide-box", gt$layout$name)
    sum(vapply(gt$grobs[boxes], function(x) !inherits(x, "zeroGrob"), logical(1)))
  }
  expect_equal(n_guides(figure_compose(rep(list(g), 3), cells, "A", 3, 1, legend_pos = "bottom")), 1)
  expect_equal(n_guides(figure_compose(rep(list(g), 3), cells, "A", 3, 1, legend_pos = "none")), 0)
  expect_equal(figure_size(cells, 17, 12)$height_cm, 12)
  expect_equal(figure_size(cells, 17, NULL)$height_cm, 17 * 8 / 30)
})

test_that("the Statistical models graph accepts the graph editor style", {
  f <- tempfile(fileext = ".pdf")
  grDevices::pdf(f, width = 10, height = 8)
  on.exit(grDevices::dev.off())
  imp <- stats_prepare_data(stats_read_table(beatox_example_file(EXAMPLE_SETTINGS$stats_file), "x.csv"))
  res <- stats_analyse_variable(imp$data, imp$variables[1], has_tank = imp$has_tank)
  skip_if_not(isTRUE(res$ok))
  expect_no_error(stats_plot_boxplot(res, style = list(legend_pos = "right", size_title = 3, col_text = "#333333",
                                                    theme = "minimal", x_angle = 90), show_x_title = FALSE))
  expect_no_error(stats_plot_boxplot(res, type = "box", style = list(theme = "bw")))
  sp <- stats_graph_spec(res)
  expect_true(sp$annotation$type %in% c("letters", "stars", "brackets"))
})

test_that("stars of the Statistical models follow alpha", {
  expect_equal(stats_stars(c(0.03, 0.004), alpha = 0.01), c("ns", "**"))
  expect_equal(stats_stars(0.03), "*")
})

test_that("Condition columns are shown as Group", {
  expect_equal(names(group_column_names(data.frame(Condition = 1, N = 2))), c("Group", "N"))
})

test_that("groups can be reordered, letters renamed from the left", {
  d <- data.frame(Sample = 1:9, Condition = factor(rep(c("A", "B", "C"), each = 3)), Value = 1:9)
  sp <- group_graph_spec(d, data.frame(estimate = c(2, 5, 8), lower = c(1, 4, 7), upper = c(3, 6, 9)),
                         annotation = list(type = "letters", labels = c(A = "a", B = "ab", C = "b")))
  sp2 <- group_graph_reorder(sp, c("C", "B", "A"))
  expect_equal(sp2$levels, c("C", "B", "A"))
  expect_equal(unname(sp2$labels <- sp2$annotation$labels), c("a", "ab", "b"))
  expect_equal(sp2$estimates$estimate, c(8, 5, 2))
  f <- tempfile(fileext = ".png")
  grDevices::png(f)
  expect_no_error(group_graph_draw(sp, style = list(group_order = c("B", "A", "C")), title = "", literal_texts = TRUE))
  grDevices::dev.off()
})

test_that("default texts of the composer", {
  d <- data.frame(Sample = 1:6, Condition = factor(rep(c("A", "B"), each = 3)), X = c(1, 2, 3, 6, 7, 8))
  res <- uni_analyse(d, "X")
  tx <- figure_default_texts(list(uni_graph_spec(res)))
  expect_equal(tx$`X-axis title`, "Group")
  lay <- figure_default_layout(c(X = "X"), 3, tx)
  expect_equal(lay$Subtitle, res$test_line)
})

test_that("graphs are ggplot objects with tooltips", {
  d <- data.frame(Sample = 1:9, Condition = factor(rep(c("A", "B", "C"), each = 3)), Value = c(1:9))
  sp <- group_graph_spec(d, data.frame(estimate = c(2, 5, 8), lower = c(1, 4, 7), upper = c(3, 6, 9)))
  g <- build_only(group_graph_draw(sp, style = list(theme = "classic", x_angle = 45, legend_pos = "bottom")))
  expect_s3_class(g, "beatox_plot")
  expect_true(inherits(g$plot, "ggplot"))
  expect_equal(nrow(g$hover), 9 + 3)
  expect_true(inherits(beatox_theme(list(theme = "minimal")), "theme"))
  fig <- figure_compose(list(g$plot, g$plot, g$plot), figure_cells(list(1:2, 3L)), "(a)", 3, 0.3)
  expect_true(inherits(fig, "patchwork"))
})
