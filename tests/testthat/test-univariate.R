# Univariate tests module ===================================================

uni_data <- function(means = c(10, 10, 15), n = 8, sd = 1, seed = 1) {
  set.seed(seed)
  k <- length(means)
  cond <- factor(rep(c("Control", paste0("C", seq_len(k - 1))), each = n),
                 levels = c("Control", paste0("C", seq_len(k - 1))))
  data.frame(
    Sample = paste0("S", seq_len(n * k)),
    Condition = cond,
    Resp = rnorm(n * k, rep(means, each = n), sd),
    stringsAsFactors = FALSE
  )
}

test_that("Levene test (Brown-Forsythe) matches the ANOVA of the deviations from the medians", {
  d <- uni_data()
  lev <- uni_levene(d$Resp, d$Condition)
  med <- tapply(d$Resp, d$Condition, median)
  z <- abs(d$Resp - med[as.character(d$Condition)])
  ref <- anova(lm(z ~ d$Condition))
  expect_equal(lev$F, ref$`F value`[1])
  expect_equal(lev$`p value`, ref$`Pr(>F)`[1])
})

test_that("Tukey HSD matches stats::TukeyHSD", {
  d <- uni_data(c(10, 11, 15))
  pairs <- uni_pairs(levels(d$Condition), "all")
  res <- uni_tukey(d$Resp, d$Condition, pairs)
  ref <- TukeyHSD(aov(Resp ~ Condition, data = d))$Condition
  expect_equal(unname(res$Difference), unname(ref[, "diff"]))
  expect_equal(unname(res$`p value`), unname(ref[, "p adj"]), tolerance = 1e-6)
  expect_equal(unname(res$`CI lower`), unname(ref[, "lwr"]), tolerance = 1e-6)
})

test_that("Dunn test gives the expected statistic without ties", {
  d <- uni_data()
  pairs <- uni_pairs(levels(d$Condition), "reference", "Control")
  res <- uni_dunn(d$Resp, d$Condition, pairs, "none")
  N <- nrow(d)
  r <- rank(d$Resp)
  rb <- tapply(r, d$Condition, mean)
  z <- (rb[["C2"]] - rb[["Control"]]) / sqrt(N * (N + 1) / 12 * (2 / 8))
  expect_equal(res$Statistic[2], z)
  expect_equal(nrow(res), 2)
})

test_that("letters follow the significant differences", {
  levs <- c("A", "B", "C")
  expect_equal(unname(uni_letters(levs, NULL)), c("a", "a", "a"))
  sig <- data.frame(Group_1 = c("A", "B"), Group_2 = c("C", "C"), stringsAsFactors = FALSE)
  expect_equal(unname(uni_letters(levs, sig)), c("a", "a", "b"))
  sig <- data.frame(Group_1 = "A", Group_2 = "C", stringsAsFactors = FALSE)
  expect_equal(unname(uni_letters(levs, sig)), c("a", "ab", "b"))
})

test_that("normal data with more than 2 conditions: ANOVA, Tukey and letters", {
  res <- uni_analyse(uni_data(), "Resp")
  expect_true(res$parametric)
  expect_equal(res$global$Test, "One-way ANOVA")
  expect_equal(res$annotation$type, "letters")
  lab <- res$annotation$labels
  expect_equal(lab[["Control"]], lab[["C1"]])
  expect_false(grepl(substr(lab[["Control"]], 1, 1), lab[["C2"]], fixed = TRUE))
})

test_that("non-parametric choice: Kruskal-Wallis and Dunn; reference: stars", {
  res <- uni_analyse(uni_data(), "Resp", test = "nonparametric", comparisons = "reference",
                     reference = "Control", p_adjust = "BH")
  expect_equal(res$global$Test, "Kruskal-Wallis test")
  expect_equal(res$annotation$type, "stars")
  expect_equal(nrow(res$pairwise), 2)
  expect_equal(res$annotation$labels[["Control"]], "")
  expect_equal(res$annotation$labels[["C1"]], "ns")
})

test_that("2 conditions: t-test or Wilcoxon test, bracket", {
  d <- uni_data(c(10, 14))
  res <- uni_analyse(d, "Resp")
  expect_true(res$global$Test %in% c("Student t-test", "Welch t-test"))
  expect_equal(res$annotation$type, "bracket")
  expect_equal(res$global$`p value`,
               t.test(d$Resp[d$Condition == "C1"], d$Resp[d$Condition == "Control"],
                      var.equal = res$homogeneous)$p.value)
  res2 <- uni_analyse(d, "Resp", test = "nonparametric")
  expect_equal(res2$global$Test, "Wilcoxon-Mann-Whitney test")
})

test_that("protected procedure hides the letters when the global test is not significant", {
  res <- uni_analyse(uni_data(c(10, 10, 10)), "Resp")
  expect_true(all(res$annotation$labels == "a"))
})

test_that("errors are explicit", {
  d <- uni_data()[1:9, ]
  expect_error(uni_analyse(d, "Resp"), "two values per group")
})

test_that("graph is drawn with the two types and a legend", {
  res <- uni_analyse(uni_data(), "Resp")
  f <- tempfile(fileext = ".pdf")
  pdf(f)
  expect_no_error(uni_plot(res, type = "mean_ci", style = list(legend_pos = "right")))
  expect_no_error(uni_plot(res, type = "box", style = list(legend_pos = "top", size_title = 3)))
  res2 <- uni_analyse(uni_data(c(10, 14)), "Resp")
  expect_no_error(uni_plot(res2))
  dev.off()
  expect_true(file.exists(f))
})

test_that("graph style is completed with the defaults", {
  st <- graph_style_complete(list(size_title = -1, col_text = "nope", legend_pos = "right"))
  expect_equal(st$size_title, graph_style_defaults()$size_title)
  expect_equal(st$col_axis_text, "#000000")
  expect_equal(graph_style_complete(list(col_text = "#333333"))$col_annot, "#333333")
  expect_equal(st$legend_pos, "right")
})

test_that("beatox_univariate() analyzes the example table", {
  out <- beatox_univariate(beatox_example_file(EXAMPLE_SETTINGS$stats_file))
  expect_true(all(c("summary", "pairwise", "annotations") %in% names(out)))
  expect_equal(nrow(out$summary), 6)
  code <- rcode_univariate(list(file = "x.csv", alpha = 0.05, comparisons = "all", reference = NULL,
                                p_adjust = "holm", test = "auto", protected = TRUE), example = FALSE)
  expect_match(code, "beatox_univariate(", fixed = TRUE)
})

test_that("the module server runs in example mode", {
  # testServer() evaluates the code in the frame of the server function itself:
  # example = TRUE is set as the default of a copy of the function
  srv <- uni_server
  formals(srv)$example <- TRUE
  shiny::testServer(srv, {
    session$setInputs(uni_alpha = "0.05", uni_comparisons = "all", uni_test = "auto",
                      uni_p_adjust = "holm", uni_protected = TRUE, uni_variable = "LOOH")
    expect_null(uni_result()$error)
    expect_equal(nrow(uni_summary()), 6)
  })
})

test_that("stars follow the conventional levels and alpha", {
  expect_equal(uni_stars(c(0.03, 0.005, 0.0005, 0.2), 0.05), c("*", "**", "***", "ns"))
  expect_equal(uni_stars(c(0.03, 0.005), 0.01), c("ns", "**"))
})

test_that("a 'Group' column is accepted instead of 'Condition'", {
  f <- tempfile(fileext = ".csv")
  write.csv(data.frame(Sample = 1:4, Group = c("A", "A", "B", "B"), X = c(1, 2, 3, 4)), f, row.names = FALSE)
  out <- stats_prepare_data(stats_read_table(f, basename(f)))
  expect_equal(levels(out$data$Condition), c("A", "B"))
})

test_that("annotations of the pairwise comparisons", {
  levs <- c("Control", "C1", "C2")
  pw <- data.frame(Group_1 = c("Control", "Control"), Group_2 = c("C1", "C2"),
                   Significance = c("ns", "**"), `Significant difference` = c("No", "Yes"),
                   check.names = FALSE, stringsAsFactors = FALSE)
  ann <- group_graph_annotation(levs, pw, "reference", "Control")
  expect_equal(unname(ann$labels), c("", "ns", "**"))
  ann <- group_graph_annotation(levs, pw, "all")
  expect_equal(ann$type, "letters")
  expect_equal(unname(ann$labels), c("a", "ab", "b"))
})

test_that("normality is tested on the residuals, with a fixed threshold", {
  d <- uni_data()
  res <- uni_analyse(d, "Resp", alpha = 0.01)
  r <- d$Resp - ave(d$Resp, d$Condition)
  expect_equal(res$shapiro_resid$`p value`, shapiro.test(r)$p.value)
  expect_equal(res$normal, shapiro.test(r)$p.value > 0.05)
  expect_equal(nrow(res$shapiro), 3)
})

test_that("normal residuals with different variances: Welch ANOVA and Games-Howell", {
  set.seed(3)
  d <- data.frame(Sample = 1:30, Condition = factor(rep(c("A", "B", "C"), each = 10)),
                  Resp = c(rnorm(10, 10, 0.5), rnorm(10, 11, 3), rnorm(10, 14, 6)))
  res <- uni_analyse(d, "Resp", test = "parametric")
  if (!res$homogeneous) {
    expect_equal(res$global$Test, "Welch ANOVA")
    expect_equal(res$global$`p value`, oneway.test(Resp ~ Condition, d, var.equal = FALSE)$p.value)
    expect_match(res$posthoc, "Games-Howell")
  }
  gh <- uni_games_howell(d$Resp, d$Condition, uni_pairs(levels(d$Condition)))
  a <- d$Resp[d$Condition == "A"]
  b <- d$Resp[d$Condition == "B"]
  se <- sqrt(var(a) / 10 + var(b) / 10)
  df <- (var(a) / 10 + var(b) / 10)^2 / ((var(a) / 10)^2 / 9 + (var(b) / 10)^2 / 9)
  expect_equal(gh$`p value`[1], ptukey(abs(mean(b) - mean(a)) / se * sqrt(2), 3, df, lower.tail = FALSE))
})

test_that("Dunnett test after an ANOVA for comparisons with the reference", {
  skip_if_not_installed("multcomp")
  d <- uni_data(c(10, 10.5, 14))
  res <- uni_analyse(d, "Resp", test = "parametric", comparisons = "reference", reference = "Control")
  if (res$homogeneous) {
    expect_match(res$posthoc, "Dunnett")
    expect_equal(nrow(res$pairwise), 2)
    expect_true(res$pairwise$`Adjusted p value`[2] < 0.05)
  }
})

test_that("potential outliers follow Tukey's rule", {
  d <- data.frame(Sample = paste0("S", 1:8), Condition = factor(rep("A", 8)), Value = c(1, 2, 2, 3, 3, 3, 4, 30))
  o <- uni_outliers(d)
  expect_equal(o$Sample, "S8")
})

test_that("groups of 2 values: Levene not assessable, no error, no NA significance", {
  d <- data.frame(Sample = 1:6, Condition = factor(rep(c("a", "b", "c"), each = 2)),
                  V = c(1, 2, 3, 5, 2, 2.5))
  expect_true(is.na(uni_levene(d$V, d$Condition)$`p value`))
  for (prot in c(TRUE, FALSE)) {
    res <- uni_analyse_safely(d, "V", protected = prot, test = "parametric")
    expect_null(res$error)
    expect_false(anyNA(res$pairwise$`Significant difference`))
    expect_match(res$decision$homogeneity, "not assessable")
  }
})

test_that("a value is removed for one variable only, with undo and R script", {
  lg <- analysis_log_new()
  srv <- uni_server
  formals(srv)$example <- TRUE
  formals(srv)$log <- lg
  shiny::testServer(srv, {
    session$setInputs(uni_variable = "LOOH", uni_alpha = "0.05", uni_comparisons = "all",
                      uni_test = "auto", uni_p_adjust = "holm")
    n0 <- uni_result()$n
    v <- uni_values_current()
    i <- which(v$Sample == "T5-I3")
    # no reason: refused
    session$setInputs(uni_values_table_rows_selected = i, uni_removal_reason = "", uni_remove_values = 1)
    expect_equal(nrow(uni_excluded()), 0)
    session$setInputs(uni_removal_reason = "Degraded sample", uni_remove_values = 2)
    expect_equal(nrow(uni_excluded()), 1)
    expect_equal(uni_result()$n, n0 - 1)
    # the other variables of the individual are kept
    expect_false(is.na(uni_clean_data()$SOD[uni_clean_data()$Sample == "T5-I3"]))
    expect_true(is.na(uni_clean_data()$LOOH[uni_clean_data()$Sample == "T5-I3"]))
    # the script reproduces the analysis
    s <- lg$getter("univariate")()
    code <- rcode_univariate(s, example = TRUE)
    expect_match(code, "exclusions = uni_exclusions", fixed = TRUE)
    f <- beatox_example_file(EXAMPLE_SETTINGS$stats_file)
    r <- beatox_univariate(f, exclusions = s$exclusions)
    expect_equal(r$results$LOOH$n, n0 - 1)
    expect_equal(r$results$LOOH$global$`p value`, uni_result()$global$`p value`)
    session$setInputs(uni_undo_values = 1)
    expect_equal(nrow(uni_excluded()), 0)
    expect_equal(uni_result()$n, n0)
  })
})

test_that("the letters are ordered by decreasing mean by default", {
  levs <- c("MB", "F", "PM")
  sig <- data.frame(Group_1 = c("MB", "F"), Group_2 = c("PM", "PM"), stringsAsFactors = FALSE)
  means <- c(MB = 1, F = 2, PM = 10)
  # PM (highest mean) gets "a"; MB and F share "b"
  expect_equal(unname(uni_letters(levs, sig, means = means)), c("b", "b", "a"))
  expect_equal(names(uni_letters(levs, sig, means = means)), levs)
  # order of the groups: the first group gets "a"
  expect_equal(unname(uni_letters(levs, sig, means = means, order = "groups")), c("a", "a", "b"))
  # same pairs of groups sharing a letter in both orders
  share <- function(l) outer(l, l, Vectorize(function(a, b) any(strsplit(a, "")[[1]] %in% strsplit(b, "")[[1]])))
  expect_equal(share(uni_letters(levs, sig, means = means)),
               share(uni_letters(levs, sig, means = means, order = "groups")))
})

test_that("the letters handle ties, missing means, factors and unknown groups", {
  sp <- function(...) {
    x <- matrix(c(...), ncol = 2, byrow = TRUE)
    data.frame(Group_1 = x[, 1], Group_2 = x[, 2])
  }
  share <- function(l) outer(l, l, Vectorize(function(a, b) any(strsplit(a, "")[[1]] %in% strsplit(b, "")[[1]])))
  # factor levels: same result as character levels
  expect_equal(
    uni_letters(factor(c("A", "B", "C")), sp("A", "C"), means = c(A = 1, B = 2, C = 3)),
    uni_letters(c("A", "B", "C"), sp("A", "C"), means = c(A = 1, B = 2, C = 3))
  )
  # the highest mean gets "a"
  expect_equal(unname(uni_letters(c("A", "B", "C"), sp("A", "C"), means = c(A = 1, B = 2, C = 3))["C"]), "a")
  # unnamed means: in the order of the groups
  expect_equal(uni_letters(c("A", "B", "C"), sp("A", "C"), means = c(1, 2, 3)),
               uni_letters(c("A", "B", "C"), sp("A", "C"), means = c(A = 1, B = 2, C = 3)))
  # pairs naming a group that is not in the graph are ignored
  expect_equal(unname(uni_letters(c("A", "B"), sp("A", "Z"))), c("a", "a"))
  # random designs: same pairs sharing a letter in both orders, and exactly
  # the non-significant pairs
  set.seed(42)
  for (r in 1:200) {
    k <- sample(3:7, 1)
    lev <- LETTERS[seq_len(k)]
    pairs <- t(utils::combn(lev, 2))
    s <- pairs[stats::runif(nrow(pairs)) < 0.4, , drop = FALSE]
    d <- data.frame(Group_1 = s[, 1], Group_2 = s[, 2])
    m <- stats::setNames(round(stats::rnorm(k), 1), lev)
    m[sample(k, 1)] <- NA
    l1 <- uni_letters(lev, d, m)
    l2 <- uni_letters(lev, d, m, order = "groups")
    expect_identical(unname(share(l1)), unname(share(l2)))
    sig <- matrix(FALSE, k, k, dimnames = list(lev, lev))
    if (nrow(s) > 0) {
      sig[s] <- TRUE
      sig[s[, 2:1, drop = FALSE]] <- TRUE
    }
    expect_identical(unname(share(l1)), unname(!sig))
  }
})

test_that("reordering the groups keeps the letters by decreasing mean", {
  spec <- list(
    levels = c("A", "B", "C"),
    data = data.frame(Condition = factor(c("A", "B", "C")), value = 1:3),
    estimates = data.frame(Condition = c("A", "B", "C"), estimate = 1:3),
    annotation = list(type = "letters", labels = c(A = "b", B = "ab", C = "a"), order = "mean")
  )
  out <- group_graph_reorder(spec, c("C", "B", "A"))
  expect_equal(out$annotation$labels[c("A", "B", "C")], c(A = "b", B = "ab", C = "a"))
  spec$annotation$order <- "groups"
  out <- group_graph_reorder(spec, c("C", "B", "A"))
  expect_equal(unname(out$annotation$labels["C"]), "a")
})
