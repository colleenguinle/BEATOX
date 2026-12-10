stats_example <- function() {
  raw <- stats_read_table(ex(S$stats_file), S$stats_file)
  stats_prepare_data(raw)
}

test_that("the statistical data table is imported and validated", {
  imp <- stats_example()
  expect_true(imp$has_tank)
  expect_equal(imp$variables, c("Proteins", "CAT", "AChE", "GST", "SOD", "LOOH"))
  expect_equal(levels(imp$data$Condition), c("Control", "Low TFA", "High TFA"))
  expect_equal(nrow(imp$data), 72)
  expect_false(any(grepl("Control|TFA", imp$data$Sample)))
})

test_that("negative values become NA and tank names are normalized", {
  raw <- data.frame(Sample = paste0("S", 1:6), Condition = rep(c("C", "E"), each = 3),
                    Tank = c("1", "t1", "T 2", "3", "3", "4"), X = c(1, -2, 3, 4, 0, 6))
  imp <- stats_prepare_data(raw)
  expect_equal(nrow(imp$replaced), 2)
  expect_equal(unique(imp$data$Tank), c("T1", "T2", "T3", "T4"))
})

test_that("a tank shared by two conditions is rejected", {
  raw <- data.frame(Sample = 1:4, Condition = c("C", "C", "E", "E"), Tank = c("T1", "T1", "T1", "T2"), X = 1:4)
  expect_error(stats_prepare_data(raw), "single group")
})

test_that("the Gamma GLMM detects the simulated effects", {
  imp <- stats_example()
  res <- stats_analyse_variable(imp$data, "GST", family = "gamma", robustness = TRUE)
  expect_true(res$ok)
  expect_true(res$use_tank)
  expect_equal(res$df2, 9 - 3)
  expect_lt(res$global$`p value`, 0.05)
  high <- res$pairwise[res$pairwise$Group_2 == "High TFA", ]
  expect_gt(high$`Change (%)`, 30)
  expect_false(is.null(res$permutation))
  expect_false(is.null(res$variability))

  null <- stats_analyse_variable(imp$data, "Proteins", family = "gamma")
  expect_gt(null$global$`p value`, 0.01)
})

test_that("the abnormal LOOH sample is flagged and the High condition is more variable", {
  imp <- stats_example()
  res <- stats_analyse_variable(imp$data, "LOOH", family = "gamma")
  expect_true("T5-I3" %in% res$residuals$Sample[res$residuals$Extreme])
  d <- stats_apply_exclusions(imp$data, data.frame(
    Row_ID = imp$data$Row_ID[imp$data$Sample == "T5-I3"], Variable = "LOOH"))
  res2 <- stats_analyse_variable(d, "LOOH", family = "gamma")
  high <- res2$variability$ratios[grepl("^High", res2$variability$ratios$Comparison), ]
  expect_equal(high$Change, "Increase")
})

test_that("the analysis without tanks uses individuals as experimental units", {
  imp <- stats_example()
  d <- imp$data
  res <- stats_analyse_variable(d, "GST", family = "gaussian", ignore_tank = TRUE)
  expect_false(res$use_tank)
  expect_equal(res$df2, 72 - 3)
})

test_that("the choice of the distribution compares both families", {
  imp <- stats_example()
  ch <- stats_model_choice(imp$data, "GST", use_tank = TRUE)
  expect_equal(nrow(ch$table), 2)
  expect_true(ch$suggestion$family %in% c("gamma", "gaussian"))
})

test_that("p-values and statistics are formatted with 4 significant digits", {
  expect_equal(stats_format_p(c(0.000012, 0.041526)), c("< 0.0001", "0.04153"))
  expect_equal(stats_F_text(3.48, 2, 9), "F(2, 9) = 3.480")
})

test_that("the permutation test enumerates every allocation when they are few", {
  set.seed(1)
  d <- data.frame(
    Condition = factor(rep(c("C", "L", "H"), each = 12), levels = c("C", "L", "H")),
    Tank = rep(paste0("T", 1:9), each = 4),
    y = stats::rgamma(36, shape = 20, rate = 20 / rep(c(1, 1.2, 1.5), each = 12))
  )
  p <- stats_tank_permutation(d, g1 = c("C", "C"), g2 = c("L", "H"))
  expect_equal(p$global$Method, "exact")
  expect_equal(p$global$`Possible allocations`, 1680)
  expect_equal(p$global$`p minimum possible`, 1 / 1680)
  expect_gte(p$global$`p value`, 1 / 1680)
  expect_equal(nrow(unique(stats_all_allocations(c(3, 3, 3)))), 1680)
})

test_that("parameters changed from the default values are flagged", {
  df <- data.frame(Parameter = c("A", "B", "C"), Value = c("0.975", "3 - 15", "x"), stringsAsFactors = FALSE)
  out <- flag_defaults(df, list(A = 0.975, B = c(2, 15)))
  # first row: version of BEATOX (traceability)
  expect_equal(out$Parameter[1], "Application")
  expect_equal(out$Value[1], APP_VERSION)
  expect_equal(out$`Changed from default`[-1], c("No", "Yes", ""))
  expect_match(rc_call("beatox_ache", c("  window_start = 3", "  window_end = 15")), "window_start = 3,  # changed (default: 2)", fixed = TRUE)
})

test_that("the group column can be named Group, Groupe, Condition or Site", {
  mk <- function(name) {
    d <- data.frame(Sample = paste0("S", 1:6), G = rep(c("A", "B"), each = 3),
                    x = c(1, 2, 3, 4, 5, 6))
    names(d)[2] <- name
    d
  }
  for (name in c("Group", "groupe", "Condition", "SITE")) {
    res <- stats_prepare_data(mk(name))
    expect_equal(sort(unique(as.character(res$data$Condition))), c("A", "B"))
    expect_equal(res$variables, "x")
  }
  # Group has priority; a second group column is not used as the group
  d <- mk("Group")
  d$Condition <- rep(c("c1", "c2"), 3)
  res <- stats_prepare_data(d)
  expect_equal(sort(unique(as.character(res$data$Condition))), c("A", "B"))
  expect_true(any(grepl("Several group columns", res$warnings)))
  expect_error(stats_prepare_data(mk("Treatment")), "Missing required column\\(s\\): Group")
})

test_that("only one group column is used when several are present", {
  base <- data.frame(Sample = paste0("S", 1:6), x = c(1, 2, 3, 4, 5, 6))
  t1 <- cbind(base, Group = rep(c("A", "B"), 3), Site = rep(1:3, 2))
  res <- stats_prepare_data(t1)
  expect_equal(res$variables, "x")
  expect_true(any(grepl("'Site' not used", res$warnings)))
  t2 <- cbind(base, Group = rep(c("A", "B"), 3), group = rep(c("C", "D"), 3))
  res <- stats_prepare_data(t2)
  expect_equal(sort(unique(as.character(res$data$Condition))), c("A", "B"))
  expect_equal(res$variables, "x")
})
