# Univariate tests - calculation functions ==================================
# Conventional comparison of the groups, response by response (module
# "Univariate tests", ids prefixed with "uni_"):
#   1. normality of the residuals (Shapiro-Wilk test on the residuals of
#      the one-way model: one test per response; the tests in each group
#      are shown as a description only);
#   2. homogeneity of the variances (Levene test centered on the medians,
#      Brown-Forsythe version, robust to non-normality);
#      the assumption tests use a fixed threshold of 0.05;
#   3. global test:
#        2 groups : Student t-test (normal residuals, equal variances),
#                   Welch t-test (normal residuals, different variances),
#                   Wilcoxon-Mann-Whitney test (residuals not normal);
#        > 2 groups: one-way ANOVA (normal residuals, equal variances),
#                   Welch ANOVA (normal residuals, different variances),
#                   Kruskal-Wallis test (residuals not normal);
#   4. pairwise comparisons (more than 2 groups):
#        after an ANOVA       : Tukey HSD (all pairs), Dunnett test (each
#                               group vs the reference);
#        after a Welch ANOVA  : Games-Howell test (all pairs, or each
#                               group vs the reference);
#        after Kruskal-Wallis : Dunn tests, p-values adjusted (Holm by
#                               default);
#      Tukey, Dunnett and Games-Howell include their own correction for
#      multiple comparisons;
#   5. letters (all pairs, > 2 groups: groups sharing a letter are not
#      significantly different) or stars (2 groups, or each group vs the
#      reference).
# The significance threshold of the comparisons is 0.05.
# The data table is the one of the Statistical models module (Sample,
# Group, optional Tank, one column per variable); the Tank
# column is not used here (individuals = experimental units).

UNI_DEFAULT_ALPHA <- 0.05

# Threshold of the assumption tests (normality, homogeneity of variances),
# independent of the threshold of the comparisons.
UNI_ASSUMPTION_ALPHA <- 0.05

UNI_P_ADJUST <- c(
  "Holm" = "holm",
  "Benjamini-Hochberg (FDR)" = "BH",
  "Bonferroni" = "bonferroni"
)

UNI_TEST_CHOICES <- c(
  "Automatic choice" = "auto",
  "Parametric" = "parametric",
  "Non-parametric" = "nonparametric"
)


## Assumption tests --------------------------------------------------------

# Shapiro-Wilk test in each condition. Not assessable with fewer than 3
# values (or identical values).
uni_shapiro <- function(values, groups) {
  levs <- levels(groups)
  rows <- lapply(levs, function(g) {
    x <- values[groups == g]
    n <- length(x)
    res <- if (n >= 3 && n <= 5000 && stats::var(x) > 0) {
      tryCatch(stats::shapiro.test(x), error = function(e) NULL)
    } else {
      NULL
    }
    data.frame(
      Group = g,
      N = n,
      W = if (is.null(res)) NA_real_ else unname(res$statistic),
      `p value` = if (is.null(res)) NA_real_ else res$p.value,
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

# Shapiro-Wilk test on the residuals of the one-way model (value minus
# the mean of its group): the normality assumed by the ANOVA and the
# t-test. One test per variable.
uni_shapiro_residuals <- function(values, groups) {
  res <- values - stats::ave(values, groups)
  n <- length(res)
  t <- if (n >= 3 && n <= 5000 && stats::var(res) > 0) {
    tryCatch(stats::shapiro.test(res), error = function(e) NULL)
  } else {
    NULL
  }
  data.frame(
    Test = "Shapiro-Wilk on the residuals",
    N = n,
    W = if (is.null(t)) NA_real_ else unname(t$statistic),
    `p value` = if (is.null(t)) NA_real_ else t$p.value,
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
}

# Potential outliers in each group (Tukey's rule: below Q1 - 1.5 IQR or
# above Q3 + 1.5 IQR). Shown to the user, never removed automatically.
uni_outliers <- function(d) {
  rows <- lapply(levels(d$Condition), function(g) {
    x <- d$Value[d$Condition == g]
    s <- d$Sample[d$Condition == g]
    q <- stats::quantile(x, c(0.25, 0.75), names = FALSE)
    iqr <- q[2] - q[1]
    lo <- q[1] - 1.5 * iqr
    hi <- q[2] + 1.5 * iqr
    out <- x < lo | x > hi
    if (!any(out)) return(NULL)
    data.frame(Sample = s[out], Group = g, Value = x[out], `Lower limit` = lo, `Upper limit` = hi,
               check.names = FALSE, stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  if (is.null(out)) {
    out <- data.frame(Sample = character(0), Group = character(0), Value = numeric(0),
                      `Lower limit` = numeric(0), `Upper limit` = numeric(0), check.names = FALSE)
  }
  out
}

# Levene test centered on the medians (Brown-Forsythe): one-way ANOVA of
# the absolute deviations from the median of each condition.
uni_levene <- function(values, groups) {
  med <- tapply(values, groups, stats::median)
  z <- abs(values - med[as.character(groups)])
  # the warning of an exact fit (no within-group variability of the
  # deviations) is handled below: test not assessable
  fit <- suppressWarnings(stats::anova(stats::lm(z ~ groups)))
  # not assessable when the deviations do not vary within the groups (e.g.,
  # 2 values per group: both deviations are equal): residual SS = 0
  ss_res <- fit$`Sum Sq`[2]
  assessable <- isTRUE(fit$Df[2] > 0) && isTRUE(ss_res > 1e-10 * max(sum(z^2), 1e-300))
  data.frame(
    Test = "Levene (centered on the medians, Brown-Forsythe)",
    F = if (assessable) fit$`F value`[1] else NA_real_,
    `df (numerator)` = fit$Df[1],
    `df (denominator)` = fit$Df[2],
    `p value` = if (assessable) fit$`Pr(>F)`[1] else NA_real_,
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
}


## Descriptive statistics ------------------------------------------------

uni_descriptive <- function(d, conf = 0.95) {
  levs <- levels(d$Condition)
  rows <- lapply(levs, function(g) {
    x <- d$Value[d$Condition == g]
    n <- length(x)
    m <- mean(x)
    s <- if (n > 1) stats::sd(x) else NA_real_
    se <- if (n > 1) s / sqrt(n) else NA_real_
    half <- if (n > 1) stats::qt(1 - (1 - conf) / 2, n - 1) * se else NA_real_
    q <- stats::quantile(x, c(0.25, 0.75), names = FALSE)
    data.frame(
      Group = g,
      N = n,
      Mean = m,
      SD = s,
      SE = se,
      `CI lower` = m - half,
      `CI upper` = m + half,
      Median = stats::median(x),
      Q1 = q[1],
      Q3 = q[2],
      Min = min(x),
      Max = max(x),
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}


## Pairwise comparisons ----------------------------------------------------

# Pairs compared: all pairs (in the order of the conditions), or each
# condition vs the reference (Group_1 = reference).
uni_pairs <- function(levs, comparisons = "all", reference = NULL) {
  if (identical(comparisons, "reference")) {
    if (is.null(reference) || !reference %in% levs) reference <- levs[1]
    others <- setdiff(levs, reference)
    return(data.frame(Group_1 = rep(reference, length(others)), Group_2 = others, stringsAsFactors = FALSE))
  }
  cmb <- utils::combn(levs, 2)
  data.frame(Group_1 = cmb[1, ], Group_2 = cmb[2, ], stringsAsFactors = FALSE)
}

# Tukey HSD (Tukey-Kramer for unequal sizes) on the pairs given.
uni_tukey <- function(values, groups, pairs, conf = 0.95) {
  k <- nlevels(groups)
  n <- tapply(values, groups, length)
  m <- tapply(values, groups, mean)
  df <- length(values) - k
  mse <- sum((values - m[as.character(groups)])^2) / df
  out <- lapply(seq_len(nrow(pairs)), function(i) {
    a <- pairs$Group_1[i]
    b <- pairs$Group_2[i]
    diff <- m[[b]] - m[[a]]
    se <- sqrt(mse / 2 * (1 / n[[a]] + 1 / n[[b]]))
    q <- abs(diff) / se
    half <- stats::qtukey(conf, k, df) * se
    data.frame(
      Difference = diff, `CI lower` = diff - half, `CI upper` = diff + half,
      Statistic = q, `p value` = stats::ptukey(q, k, df, lower.tail = FALSE),
      check.names = FALSE
    )
  })
  res <- do.call(rbind, out)
  res$`Adjusted p value` <- res$`p value`
  res
}

# t-tests with the pooled variance of the ANOVA (residual mean square),
# p-values adjusted with 'method' over the pairs given.
uni_pooled_t <- function(values, groups, pairs, method = "holm", conf = 0.95) {
  k <- nlevels(groups)
  n <- tapply(values, groups, length)
  m <- tapply(values, groups, mean)
  df <- length(values) - k
  mse <- sum((values - m[as.character(groups)])^2) / df
  out <- lapply(seq_len(nrow(pairs)), function(i) {
    a <- pairs$Group_1[i]
    b <- pairs$Group_2[i]
    diff <- m[[b]] - m[[a]]
    se <- sqrt(mse * (1 / n[[a]] + 1 / n[[b]]))
    t <- diff / se
    half <- stats::qt(1 - (1 - conf) / 2, df) * se
    data.frame(
      Difference = diff, `CI lower` = diff - half, `CI upper` = diff + half,
      Statistic = t, `p value` = 2 * stats::pt(-abs(t), df),
      check.names = FALSE
    )
  })
  res <- do.call(rbind, out)
  res$`Adjusted p value` <- stats::p.adjust(res$`p value`, method = method)
  res
}

# Games-Howell test (unequal variances): Welch t statistics, Welch-
# Satterthwaite degrees of freedom, studentized range distribution for k
# groups (own correction for multiple comparisons).
uni_games_howell <- function(values, groups, pairs, conf = 0.95) {
  k <- nlevels(groups)
  n <- tapply(values, groups, length)
  m <- tapply(values, groups, mean)
  v <- tapply(values, groups, stats::var)
  out <- lapply(seq_len(nrow(pairs)), function(i) {
    a <- pairs$Group_1[i]
    b <- pairs$Group_2[i]
    diff <- m[[b]] - m[[a]]
    va <- v[[a]] / n[[a]]
    vb <- v[[b]] / n[[b]]
    se <- sqrt(va + vb)
    df <- (va + vb)^2 / (va^2 / (n[[a]] - 1) + vb^2 / (n[[b]] - 1))
    t <- diff / se
    half <- stats::qtukey(conf, k, df) / sqrt(2) * se
    data.frame(
      Difference = diff, `CI lower` = diff - half, `CI upper` = diff + half,
      Statistic = t, df = df, `p value` = stats::ptukey(abs(t) * sqrt(2), k, df, lower.tail = FALSE),
      check.names = FALSE
    )
  })
  res <- do.call(rbind, out)
  res$`Adjusted p value` <- res$`p value`
  res
}

# Dunnett test: each group vs the reference after an ANOVA (multcomp,
# single-step adjustment from the multivariate t distribution; random
# seed fixed for reproducible p-values).
uni_dunnett <- function(values, groups, reference, conf = 0.95) {
  grp <- stats::relevel(droplevels(groups), ref = reference)
  fit <- stats::aov(values ~ grp)
  gl <- multcomp::glht(fit, linfct = do.call(multcomp::mcp, list(grp = "Dunnett")))
  s <- stats_with_seed(1, summary(gl))
  ci <- stats_with_seed(1, stats::confint(gl, level = conf))$confint
  data.frame(
    Difference = unname(s$test$coefficients),
    `CI lower` = unname(ci[, "lwr"]),
    `CI upper` = unname(ci[, "upr"]),
    Statistic = unname(s$test$tstat),
    `p value` = unname(s$test$pvalues),
    `Adjusted p value` = unname(s$test$pvalues),
    check.names = FALSE
  )
}

# Dunn test (rank sums of the Kruskal-Wallis test, with the correction
# for ties), p-values adjusted with 'method' over the pairs given.
uni_dunn <- function(values, groups, pairs, method = "holm") {
  N <- length(values)
  r <- rank(values)
  rbar <- tapply(r, groups, mean)
  n <- tapply(values, groups, length)
  ties <- table(values)
  tie_corr <- sum(ties^3 - ties) / (12 * (N - 1))
  s2 <- N * (N + 1) / 12 - tie_corr
  out <- lapply(seq_len(nrow(pairs)), function(i) {
    a <- pairs$Group_1[i]
    b <- pairs$Group_2[i]
    z <- (rbar[[b]] - rbar[[a]]) / sqrt(s2 * (1 / n[[a]] + 1 / n[[b]]))
    data.frame(
      `Difference of mean ranks` = rbar[[b]] - rbar[[a]],
      Statistic = z, `p value` = 2 * stats::pnorm(-abs(z)),
      check.names = FALSE
    )
  })
  res <- do.call(rbind, out)
  res$`Adjusted p value` <- stats::p.adjust(res$`p value`, method = method)
  res
}


## Letters (compact letter display) -----------------------------------------
# Insert-absorb algorithm (Piepho, 2004): conditions sharing a letter are
# not significantly different. Order of the letters ('order'):
#   "mean"  : groups ranked by decreasing mean ('means', named by group),
#             the highest group gets "a";
#   "groups": the first group in the order of the graph gets "a".
# The letters are returned in the order of 'levs' (order of the graph).
LETTER_ORDER_CHOICES <- c("By decreasing mean (a = highest)" = "mean",
                          "By order of the groups" = "groups")

uni_letters <- function(levs, sig_pairs, means = NULL, order = "mean") {
  levs <- as.character(levs)
  graph_levs <- levs
  if (identical(order, "mean") && !is.null(means)) {
    # means named by group, or given in the order of levs
    m <- if (is.null(names(means))) as.numeric(means) else unname(means[levs])
    if (length(m) == length(levs)) levs <- levs[order(-m, seq_along(levs), na.last = TRUE)]
  }
  # pairs of groups that are not in levs are ignored
  if (!is.null(sig_pairs) && nrow(sig_pairs) > 0) {
    sig_pairs <- sig_pairs[as.character(sig_pairs$Group_1) %in% levs &
                             as.character(sig_pairs$Group_2) %in% levs, , drop = FALSE]
  }
  k <- length(levs)
  cols <- list(rep(TRUE, k))
  absorb <- function(cols) {
    keep <- rep(TRUE, length(cols))
    for (i in seq_along(cols)) {
      for (j in seq_along(cols)) {
        if (i != j && keep[i] && keep[j] && all(!cols[[i]] | cols[[j]]) &&
            (any(cols[[i]] != cols[[j]]) || i > j)) {
          keep[i] <- FALSE
        }
      }
    }
    cols[keep]
  }
  if (!is.null(sig_pairs) && nrow(sig_pairs) > 0) {
    for (p in seq_len(nrow(sig_pairs))) {
      i <- match(as.character(sig_pairs$Group_1[p]), levs)
      j <- match(as.character(sig_pairs$Group_2[p]), levs)
      new <- list()
      for (cl in cols) {
        if (cl[i] && cl[j]) {
          c1 <- cl
          c1[i] <- FALSE
          c2 <- cl
          c2[j] <- FALSE
          new <- c(new, list(c1, c2))
        } else {
          new <- c(new, list(cl))
        }
      }
      cols <- absorb(new)
    }
  }
  # letters in the order of the groups: columns sorted by their first
  # member, then by the following ones
  key <- lapply(seq_len(k), function(i) !vapply(cols, `[`, logical(1), i))
  cols <- cols[do.call(base::order, key)]
  # beyond 26 letters: a to z, then A to Z, then a1, b1...
  symbols <- c(letters, LETTERS)
  if (length(cols) > length(symbols)) {
    symbols <- c(symbols, paste0(rep(letters, ceiling(length(cols) / 26)),
                                 rep(seq_len(ceiling(length(cols) / 26)), each = 26)))
  }
  lab <- vapply(seq_len(k), function(g) {
    paste(symbols[which(vapply(cols, function(cl) cl[g], logical(1)))], collapse = "")
  }, character(1))
  stats::setNames(lab, levs)[graph_levs]
}

# Stars of a p-value (conventional levels, independent of alpha):
# * p < 0.05, ** p < 0.01, *** p < 0.001; "ns" when p >= alpha (not
# significant at the chosen threshold).
UNI_ALPHA_CHOICES <- c("0.05" = 0.05, "0.01" = 0.01, "0.001" = 0.001)

uni_stars <- function(p, alpha = UNI_DEFAULT_ALPHA) {
  ifelse(is.na(p), "",
         ifelse(p >= alpha, "ns",
                ifelse(p < 0.001, "***", ifelse(p < 0.01, "**", "*"))))
}


## Analysis of one variable ---------------------------------------

#   data        : data of stats_prepare_data() (columns Sample, Condition,
#                 variables)
#   comparisons : "all" (all pairs) or "reference" (each condition vs
#                 the reference)
#   p_adjust    : correction of the p-values of the pairwise comparisons
#                 (stats::p.adjust method)
#   test        : "auto", "parametric" or "nonparametric"
#   protected   : pairwise differences shown (letters, stars) only when
#                 the global test is significant
#   letter_order: "mean" (a = highest mean) or "groups" (a = first group)
uni_analyse <- function(data, variable, alpha = UNI_DEFAULT_ALPHA, comparisons = "all",
                        reference = NULL, p_adjust = "holm", test = "auto", protected = TRUE,
                        letter_order = "mean") {
  d <- data.frame(
    Sample = data$Sample,
    Condition = data$Condition,
    Value = data[[variable]],
    stringsAsFactors = FALSE
  )
  d <- d[!is.na(d$Value), , drop = FALSE]
  d$Condition <- droplevels(factor(d$Condition))
  levs <- levels(d$Condition)
  k <- length(levs)
  if (k < 2) stop("At least two groups with values are needed.", call. = FALSE)
  n_g <- table(d$Condition)
  if (any(n_g < 2)) {
    stop(
      "At least two values per group are needed. Group(s) with fewer than ",
      "two values: ", paste(names(n_g)[n_g < 2], collapse = ", "), ".",
      call. = FALSE
    )
  }
  if (identical(comparisons, "reference") && (is.null(reference) || !reference %in% levs)) {
    reference <- levs[1]
  }
  x <- d$Value
  g <- d$Condition

  # 1-2. Assumption tests (fixed threshold UNI_ASSUMPTION_ALPHA)
  a_alpha <- UNI_ASSUMPTION_ALPHA
  shapiro <- uni_shapiro(x, g)
  shapiro_resid <- uni_shapiro_residuals(x, g)
  normal_ok <- !is.na(shapiro_resid$`p value`) && shapiro_resid$`p value` > a_alpha
  levene <- uni_levene(x, g)
  # Levene not assessable (too few values per group): equal variances assumed
  homogeneous <- is.na(levene$`p value`) || levene$`p value` > a_alpha

  parametric <- switch(test, parametric = TRUE, nonparametric = FALSE, normal_ok)

  # 3. Global test
  pairs <- if (k == 2) {
    if (identical(comparisons, "reference")) {
      data.frame(Group_1 = reference, Group_2 = setdiff(levs, reference), stringsAsFactors = FALSE)
    } else {
      data.frame(Group_1 = levs[1], Group_2 = levs[2], stringsAsFactors = FALSE)
    }
  } else {
    uni_pairs(levs, comparisons, reference)
  }
  N <- length(x)
  p_adjust_name <- names(UNI_P_ADJUST)[UNI_P_ADJUST == p_adjust]

  if (k == 2) {
    a <- x[g == pairs$Group_1]
    b <- x[g == pairs$Group_2]
    if (parametric) {
      tt <- stats::t.test(b, a, var.equal = homogeneous)
      test_name <- if (homogeneous) "Student t-test" else "Welch t-test"
      sp <- sqrt(((length(a) - 1) * stats::var(a) + (length(b) - 1) * stats::var(b)) / (length(a) + length(b) - 2))
      global <- data.frame(
        Test = test_name, Statistic = "t", Value = unname(tt$statistic),
        df = as.character(round(unname(tt$parameter), 2)), `p value` = tt$p.value,
        `Effect size` = "Cohen's d", `Effect size value` = (mean(b) - mean(a)) / sp,
        check.names = FALSE, stringsAsFactors = FALSE
      )
      pw <- data.frame(
        Difference = mean(b) - mean(a), `CI lower` = tt$conf.int[1], `CI upper` = tt$conf.int[2],
        Statistic = unname(tt$statistic), `p value` = tt$p.value, check.names = FALSE
      )
    } else {
      wt <- suppressWarnings(stats::wilcox.test(b, a, exact = NULL, correct = TRUE))
      test_name <- "Wilcoxon-Mann-Whitney test"
      z <- stats::qnorm(wt$p.value / 2)
      global <- data.frame(
        Test = test_name, Statistic = "W", Value = unname(wt$statistic),
        df = "", `p value` = wt$p.value,
        `Effect size` = "r (|z| / sqrt(N))", `Effect size value` = abs(z) / sqrt(N),
        check.names = FALSE, stringsAsFactors = FALSE
      )
      pw <- data.frame(
        `Difference of medians` = stats::median(b) - stats::median(a),
        Statistic = unname(wt$statistic), `p value` = wt$p.value, check.names = FALSE
      )
    }
    pw$`Adjusted p value` <- pw$`p value`
    posthoc <- "No pairwise test needed (2 groups): the global test compares the two groups."
  } else if (parametric && homogeneous) {
    fit <- stats::anova(stats::lm(x ~ g))
    ss <- fit$`Sum Sq`
    test_name <- "One-way ANOVA"
    global <- data.frame(
      Test = test_name, Statistic = "F", Value = fit$`F value`[1],
      df = paste0(fit$Df[1], ", ", fit$Df[2]), `p value` = fit$`Pr(>F)`[1],
      `Effect size` = "\u03b7\u00b2", `Effect size value` = ss[1] / sum(ss),
      check.names = FALSE, stringsAsFactors = FALSE
    )
    if (identical(comparisons, "reference")) {
      pw <- uni_dunnett(x, g, reference)
      posthoc <- "Dunnett test (each group vs the reference), single-step adjustment for multiple comparisons"
    } else {
      pw <- uni_tukey(x, g, pairs)
      posthoc <- "Tukey HSD test (Tukey-Kramer), adjusted for all pairwise comparisons"
    }
  } else if (parametric) {
    wa <- stats::oneway.test(x ~ g, var.equal = FALSE)
    ss <- stats::anova(stats::lm(x ~ g))$`Sum Sq`
    test_name <- "Welch ANOVA"
    global <- data.frame(
      Test = test_name, Statistic = "F", Value = unname(wa$statistic),
      df = paste0(round(unname(wa$parameter[1]), 2), ", ", round(unname(wa$parameter[2]), 2)), `p value` = wa$p.value,
      `Effect size` = "\u03b7\u00b2", `Effect size value` = ss[1] / sum(ss),
      check.names = FALSE, stringsAsFactors = FALSE
    )
    pw <- uni_games_howell(x, g, pairs)
    posthoc <- paste0(
      "Games-Howell test (unequal variances)",
      if (identical(comparisons, "reference")) ", comparisons with the reference" else "",
      ", adjusted for multiple comparisons"
    )
  } else {
    kw <- stats::kruskal.test(x ~ g)
    test_name <- "Kruskal-Wallis test"
    global <- data.frame(
      Test = test_name, Statistic = "H (\u03c7\u00b2)", Value = unname(kw$statistic),
      df = as.character(unname(kw$parameter)), `p value` = kw$p.value,
      `Effect size` = "\u03b5\u00b2 (H / (N - 1))", `Effect size value` = unname(kw$statistic) / (N - 1),
      check.names = FALSE, stringsAsFactors = FALSE
    )
    pw <- uni_dunn(x, g, pairs, p_adjust)
    posthoc <- paste0("Dunn test, p-values adjusted with the ", p_adjust_name, " method")
  }
  global_sig <- isTRUE(global$`p value` < alpha)
  global$Significance <- if (global_sig) "Significant" else "Not significant"

  pairwise <- cbind(pairs, pw)
  pairwise$Significance <- uni_stars(pairwise$`Adjusted p value`, alpha)
  # p-value not calculable (e.g., too few degrees of freedom): not significant
  pairwise$`Significant difference` <- ifelse(!is.na(pairwise$`Adjusted p value`) &
                                                pairwise$`Adjusted p value` < alpha, "Yes", "No")

  # 5. Annotations of the graph
  show_pairs <- !(isTRUE(protected) && !global_sig && k > 2)
  sig <- pairwise[pairwise$`Significant difference` == "Yes", , drop = FALSE]
  if (!show_pairs) sig <- sig[0, , drop = FALSE]
  annotation <- if (k == 2) {
    list(type = "bracket", label = pairwise$Significance[1], pair = c(pairwise$Group_1[1], pairwise$Group_2[1]))
  } else if (identical(comparisons, "reference")) {
    lab <- stats::setNames(rep("", k), levs)
    lab[pairwise$Group_2] <- if (show_pairs) pairwise$Significance else "ns"
    list(type = "stars", labels = lab, reference = reference)
  } else {
    list(type = "letters", labels = uni_letters(levs, sig, means = tapply(x, g, mean), order = letter_order),
         order = letter_order)
  }

  # Text of the decision (for the interface and the export)
  fmt_p <- function(p) if (is.na(p)) "not assessable" else stats_p_text(p)
  sw_txt <- if (is.na(shapiro_resid$`p value`)) {
    "not assessable (fewer than 3 values, or identical values)"
  } else if (normal_ok) {
    paste0("accepted (Shapiro-Wilk on the residuals, ", fmt_p(shapiro_resid$`p value`), ")")
  } else {
    paste0("rejected (Shapiro-Wilk on the residuals, ", fmt_p(shapiro_resid$`p value`), ")")
  }
  lev_txt <- if (is.na(levene$`p value`)) {
    "not assessable (too few values per group): equal variances assumed"
  } else {
    paste0(if (homogeneous) "accepted" else "rejected", " (", fmt_p(levene$`p value`), ")")
  }
  choice_txt <- switch(
    test,
    parametric = paste0("Parametric tests chosen by the user: ", test_name, "."),
    nonparametric = "Non-parametric tests chosen by the user.",
    if (!parametric) {
      paste0("Residuals not normal: ", if (k == 2) "Wilcoxon-Mann-Whitney test." else "Kruskal-Wallis test.")
    } else if (homogeneous) {
      paste0("Normal residuals and homogeneous variances: ", test_name, ".")
    } else {
      paste0("Normal residuals but variances not homogeneous: ", test_name, ".")
    }
  )

  list(
    variable = variable,
    label = stats_biomarker_label(variable),
    data = d,
    levels = levs,
    k = k,
    n = N,
    alpha = alpha,
    comparisons = if (k == 2) "pair" else comparisons,
    reference = reference,
    p_adjust = p_adjust,
    test = test,
    protected = protected,
    letter_order = letter_order,
    descriptive = uni_descriptive(d),
    shapiro = shapiro,
    shapiro_resid = shapiro_resid,
    outliers = uni_outliers(d),
    levene = levene,
    normal = normal_ok,
    homogeneous = homogeneous,
    parametric = parametric,
    global = global,
    posthoc = posthoc,
    pairwise = pairwise,
    annotation = annotation,
    decision = list(normality = sw_txt, homogeneity = lev_txt, choice = choice_txt),
    test_line = paste0(
      test_name, ": ", global$Statistic, " = ", stats_fmt(global$Value),
      if (nzchar(global$df)) paste0(" (df = ", global$df, ")") else "",
      ", ", stats_p_text(global$`p value`)
    )
  )
}

uni_analyse_safely <- function(...) {
  tryCatch(uni_analyse(...), error = function(e) list(error = conditionMessage(e)))
}

# One row of the summary table (all variables).
uni_summary_row <- function(res, variable) {
  if (!is.null(res$error)) {
    return(data.frame(
      `Variable` = stats_biomarker_label(variable), N = NA_integer_,
      Normality = "", `Homogeneity of variances` = "", `Global test` = "",
      `p value` = NA_real_, Significance = res$error, `Pairwise differences` = "",
      check.names = FALSE, stringsAsFactors = FALSE
    ))
  }
  pd <- res$pairwise[res$pairwise$`Significant difference` == "Yes", , drop = FALSE]
  pairs_txt <- if (res$annotation$type == "letters") {
    paste0(names(res$annotation$labels), ": ", res$annotation$labels, collapse = "; ")
  } else if (nrow(pd) == 0) {
    "none"
  } else {
    paste0(pd$Group_2, " vs ", pd$Group_1, " (", pd$Significance, ")", collapse = "; ")
  }
  data.frame(
    `Variable` = res$label,
    N = res$n,
    Normality = if (is.na(res$shapiro_resid$`p value`)) "Not assessable" else if (res$normal) "Accepted" else "Not accepted",
    `Homogeneity of variances` = if (is.na(res$levene$`p value`)) "Not assessable" else
      if (res$homogeneous) "Accepted" else "Not accepted",
    `Global test` = res$global$Test,
    `p value` = res$global$`p value`,
    Significance = res$global$Significance,
    `Pairwise differences` = pairs_txt,
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
}


## Graph --------------------------------------------------------------------
# Mean and 95 % confidence interval of each group (type "mean_ci"), or
# boxplot (type "box"), with the individual values (optional), and the
# letters / stars of the pairwise comparisons. Drawn by group_graph_draw()
# with the appearance of the graph editor ('style').

uni_graph_spec <- function(res) {
  desc <- res$descriptive
  ann <- res$annotation
  if (ann$type == "bracket") {
    ann <- list(type = "brackets", pairs = data.frame(
      Group_1 = ann$pair[1], Group_2 = ann$pair[2], label = ann$label, stringsAsFactors = FALSE
    ))
  }
  group_graph_spec(
    data = res$data,
    estimates = data.frame(estimate = desc$Mean, lower = desc$`CI lower`, upper = desc$`CI upper`),
    annotation = ann,
    title = res$label,
    subtitle = res$test_line,
    y_label = if (!is.null(res$unit)) res$unit else res$label,
    x_label = "Group",
    estimate_label = "mean"
  )
}

uni_plot <- function(res, type = "mean_ci", show_points = TRUE, show_test = TRUE,
                     title = NULL, x_label = NULL, y_label = NULL, style = list(),
                     show_x_title = TRUE, subtitle = NULL, ylim = NULL, limits_only = FALSE) {
  group_graph_draw(
    uni_graph_spec(res), type = type, show_points = show_points, style = style,
    title = title, subtitle = subtitle, x_label = x_label, y_label = y_label,
    show_subtitle = graph_show_stats(show_test), show_x_title = show_x_title,
    ylim = ylim, limits_only = limits_only
  )
}
