# Statistical strategy of BEATOX

This vignette describes the statistical strategy of the Statistical
models module and of the integrated indices of the Multivariate analyses
module: the choices, their justification and their limits. The tab “00.
Statistical strategy” of the Statistical models module gives a shorter
version of the same text. The strategy is defined before the analysis
and is the same for every variable and every study, so that results can
be compared and are harder to tune to the data.

## Which module to use?

BEATOX offers two ways of comparing groups:

- **Univariate tests**: the conventional approach (normality and
  homogeneity tests, then ANOVA, Welch ANOVA or Kruskal-Wallis and post
  hoc tests). Each individual is treated as independent. It suits
  designs without tanks (one individual per experimental unit) and users
  who need the tests most often reported in the literature.
- **Statistical models** (this vignette): one generalized linear (mixed)
  model per variable. It is the recommended choice when individuals
  share tanks, because the tank, not the individual, is then the
  experimental unit.

## 1. One model per variable

Instead of a sequence of preliminary tests (normality, homogeneity of
variances) followed by a choice between parametric and non-parametric
tests, each variable is described by one generalized linear (mixed)
model, which compares the conditions. This follows the recent
recommendations for ecotoxicity data (Daniels et al., 2026; Moe et al.,
2025). The models are fitted with glmmTMB (Brooks et al., 2017):

- with a `Tank` column: `variable ~ Group + (1 | Tank)`;
- without a `Tank` column: `variable ~ Group`.

## 2. Experimental units and pseudoreplication

Individuals of the same tank share the same water and are not
independent: the tank is the experimental unit (Hurlbert, 1984). The
tank is a random effect of the model, and the tests use the number of
tanks (section 5). We recommend at least 4 tanks per condition: with 3
tanks per condition, an exact permutation test of a pairwise comparison
cannot give a p-value below 0.1 (section 6). With 2 tanks, the module
warns that the power is very low. Ignoring the tank effect is possible
only when justified before the analysis, and is flagged in the results.

**Singular fits.** With few tanks, the variance between tanks is often
estimated at zero. This is not an error: the module flags it, and the
condition effect is still tested at the level of the tanks, which is
conservative. Convergence problems are flagged in the same way.

## 3. Distribution instead of transformation

Activities and concentrations are strictly positive, typically
right-skewed, and their standard deviation increases roughly in
proportion to the mean (constant coefficient of variation), which is
what the Gamma distribution assumes. The Gamma distribution with a log
link describes this directly; it is the default, and the data are never
transformed. Effects are then expressed as % change relative to the
reference condition. The Gaussian model is the documented alternative,
used only when the Gamma model clearly does not fit.

The distribution is chosen using (randomized) quantile residuals (Dunn
and Smyth, 1996) computed within the full model, without showing any
treatment p-value (tab 02). The distribution of the pooled raw values is
not checked, because a treatment effect alone would widen it.

## 4. Model checking

Randomized quantile residuals follow a standard normal distribution when
the model is adequate, whatever the distribution. The module shows their
Q-Q plot, their distribution per condition and observed vs predicted
values; residuals beyond ± 2.5 are flagged as potential outliers.

## 5. Tests and degrees of freedom

- **Global test**: Wald F test of the condition effect.
- **Comparisons**: each condition vs the reference (Holm adjustment), or
  all pairs (Tukey adjustment); two-sided Wald t tests.
- **Degrees of freedom**: the tests use the number of experimental units
  (tanks, or individuals when there is no Tank column), not the number
  of individuals sampled: Wald F and t tests with (number of
  experimental units − number of conditions) degrees of freedom (e.g.,
  for 3 conditions × 3 tanks, 9 − 3 = 6 degrees of freedom). This is
  more cautious than the asymptotic tests of glmmTMB, which would treat
  the variability between tanks as perfectly known.

## 6. Permutation test (robustness check)

An optional permutation test exchanges whole tanks (or individuals)
between conditions and uses the F statistic of the tank means: it does
not depend on the distribution. When the number of distinct allocations
of the tanks to the conditions is small, every allocation is enumerated
(exact test). For example, with 3 conditions of 3 tanks, there are 9! /
(3! 3! 3!) = 1,680 allocations, i.e., 280 distinct partitions of the
tanks (swapping the labels of groups of equal size does not change the F
statistic). The smallest p-value the test can reach is therefore 1/280 ≈
0.004. Otherwise, 9,999 random permutations are used (fixed seed,
reproducible). For the pairwise comparisons, with 3 tanks per condition
the smallest attainable p-value is 0.1: the permutation test is then
only informative for the global test. If the model and the permutation
test disagree, the module warns the user.

## 7. Effect sizes

Each comparison is given as a % change (Gamma) or a difference
(Gaussian) with its confidence interval (95% by default). The marginal
and conditional R² and the intra-class correlation (ICC) of the tanks
are given (Nakagawa et al., 2017). Results should be interpreted with
the effect sizes and their intervals, not with the p-values alone.

## 8. Potential outliers

Values are never removed automatically. A value can be removed only for
a documented biological or technical reason (pipetting error, degraded
sample), never because it is extreme or changes the result (Daniels et
al., 2026). Every removal is recorded with its reason, in the Excel
export and in the R script, and a sensitivity analysis shows what it
changes.

## 9. Inter-individual variability

A change in inter-individual variability (an increase or decrease) may
be an early sign of disruption, even when the mean remains unchanged
(Szabó et al., 2021). The model is refitted with a separate dispersion
parameter for each condition (likelihood ratio test against a common
dispersion). The measure of variability depends on the distribution: the
coefficient of variation (CV = standard deviation / mean) with the Gamma
model; the standard deviation (SD) with the Gaussian model. When
individuals are kept in tanks, this refers to inter-individual
variability within the tanks. For reliable estimates, we recommend at
least 4 degrees of freedom within each condition (e.g., 5 individuals,
or 3 tanks of 3 individuals) and, with tanks, at least 2 individuals per
tank. The module warns when the variability is estimated from fewer than
4 degrees of freedom.

## 10. Responses normalized to protein content

Specific activities and concentrations per mg of protein are analyzed as
such. With a Gamma model and a log link, this is equivalent to a model
of the activity per volume of extract with the logarithm of the protein
concentration as an offset, i.e., it assumes that the activity is
proportional to the protein content. If the protein content differs
between conditions, a treatment effect on the proteins can appear in the
normalized responses: the results of the `Proteins` response should
therefore be read together with those of the normalized responses.

## 11. Several variables

Each response has its own model; the comparisons within a response are
adjusted (Holm or Tukey). Across responses, the risk that one of them is
significant by chance increases with their number. The optional
Benjamini-Hochberg correction controls the false discovery rate across
responses; it is recommended when many responses are analyzed without a
prior hypothesis on each of them.

## 12. IBR-T index

BEATOX uses an adaptation of the IBR-T (Integrative Biomarker Response –
Threshold; Catteau et al., 2023), itself based on the IBRv2 (Sanchez et
al., 2013). In the original IBR-T, a response is integrated when its
deviation from the reference exceeds a threshold derived from a
reference distribution. The sample sizes of laboratory exposures rarely
allow such thresholds to be defined. BEATOX therefore integrates, for
each condition, the responses whose adjusted p-value vs the reference is
below α. The index needs at least 3 conditions (reference included). Its
limits:

- it is relative to the conditions of the study: values cannot be
  compared between studies;
- the selection of the responses depends on the statistical power: with
  more experimental units, smaller deviations become significant and the
  IBR-T increases;
- with few conditions (minimum 3), the standard deviation of each
  response is computed from few values, so the deviation indices are
  strongly constrained; the IBR-T summarizes the responses but does not
  replace the effect sizes.

## 13. Good practice

The parameters of the analysis (distribution, reference condition, α,
correction across responses, robustness check) and the criteria for
removing values should be decided before the analysis, ideally in the
protocol of the study. The R script of the R code module and the
“Analysis Parameters” sheet of the export record every choice; the
parameters that differ from the default values are flagged.

## References

- Brooks ME et al. (2017) The R Journal 9:378-400.
- Catteau A et al. (2023) Journal of Environmental Management
  341:118049.
- Daniels B, Gräff T, Kotschik P, Walter-Rohde S (2026) Integrated
  Environmental Assessment and Management 22:706-716.
- Dunn PK, Smyth GK (1996) Journal of Computational and Graphical
  Statistics 5:236-244.
- Hurlbert SH (1984) Ecological Monographs 54:187-211.
- Moe SJ, Fox DR, Wolf R (2025) Integrated Environmental Assessment and
  Management 21:475-476.
- Nakagawa S, Johnson PCD, Schielzeth H (2017) Journal of the Royal
  Society Interface 14:20170213.
- Sanchez W, Burgeot T, Porcher JM (2013) Environmental Science and
  Pollution Research 20:2721-2725.
- Szabó B, Lang Z, Kövér S, Bakonyi G (2021) Ecotoxicology and
  Environmental Safety 217:112260.
