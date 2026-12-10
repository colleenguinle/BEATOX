# UI - Statistical models tab content ====================================

# Collapsible sub-section of the "00. Statistical strategy" tab (the title
# hides / shows the text, as the other explanation boxes of the app).
stats_section <- function(title, ...) {
  div(class = "formula-box strategy-section", h3(title), ...)
}

stats_strategy_ui <- function() tagList(

  h2(STATS_STRATEGY_TITLE),

  stats_strategy_intro(),

  stats_section(
    "1. One statistical model instead of a series of statistical tests",
    p(
      "In ecotoxicology, the classical statistical approach involves first checking ",
      "whether the data follow a normal distribution and whether the variances are ",
      "homogeneous, so that the most appropriate multisample comparison test can then be applied ",
      "(e.g., ANOVA, Kruskal-Wallis test). However, when the sample size is small, ", 
      "these preliminary tests are very often unreliable. Experts now recommend another ",
      "approach: building ", strong("one statistical model"), " that describes ",
      "how the experiment was done and how the data vary, then comparing the experimental ",
      span("groups inside this model (", .noWS = "after"), stats_cite("Daniels et al. 2026", STATS_DOI[["daniels"]]), span("; ", .noWS = "before"),
      stats_cite("Moe et al. 2025", STATS_DOI[["moe"]]), span("). ", .noWS = "before"),
      "The models used here are generalized linear (mixed) models: ",
      strong("GLM"), " or ", strong("GLMM"), span(" (", .noWS = "after"), stats_cite("Bolker et al. 2009", STATS_DOI[["bolker"]]),
      span("), fitted with the R package glmmTMB (", .noWS = c("before", "after")),
      stats_cite("Brooks et al. 2017", STATS_DOI[["brooks"]]), span(").", .noWS = "before")
    )
  ),

  stats_section(
    "2. Individuals from the same tank are not independent",
    p(
      "Two individuals from the same tank share the same exposure parameters ",
      "(e.g., water quality, light, food): they resemble each other more than two individuals ",
      "from different tanks. Counting them as independent experimental units overestimates ",
      "the amount of information in the data and produces ",
      "false 'significant' results. This error is called ",
      strong("pseudoreplication"), span(" (", .noWS = "after"), stats_cite("Hurlbert 1984", STATS_DOI[["hurlbert"]]), span(").", .noWS = "before")
    ),
    tags$ul(
      tags$li(
        strong("With a 'Tank' column in your dataset: "), "the tank effect is included in the ",
        "model, and the experimental unit (the true replicate of the experimental group) ",
        "is the tank. Aim for at least 4-5 tanks per group."
      ),
      tags$li(
        strong("Without a 'Tank' column in your dataset "), "(e.g., animals collected in the ",
        "field): each individual (biological replicate) is an experimental unit."
      )
    ),
    p(
      span("With few tanks, the variance between tanks can be estimated as zero (", .noWS = "after"),
      strong("singular fit", .noWS = "after"), span("). This is frequent and not an error: the module ", .noWS = "before"),
      "flags it, and the group effect is still tested at the level of the tanks ",
      "(point 5)."
    )
  ),

  stats_section(
    "3. Choosing the appropriate probability distribution",
    p(
      "The variables commonly studied in ecotoxicology (e.g., enzyme activities, ", 
      "metabolite concentrations) are strictly positive, often ",
      "include a few extreme values, and vary more when the mean is higher. The ",
      strong("Gamma distribution"), " with a log link is well suited to ",
      "this kind of data; it is therefore the default model of this module. ",
      "Your data are not transformed: the model works on the values you measured, ",
      "as recommended by ",
      stats_cite("Daniels et al. (2026)", STATS_DOI[["daniels"]]), span(".", .noWS = "before")
    ),
    p(
      "With the ", strong("Gamma model", .noWS = "after"), span(", the effect of a group is expressed ", .noWS = "before"),
      "as a percentage change (e.g., 'the group increases GST by 45% compared ",
      "with the control'). Conversely, the alternative ", strong("Gaussian model"),
      " (the classical 'normal' model) expresses the effect as an absolute difference ",
      "(e.g., '+3.2 units relative to the control'). The Gaussian model is used only when the ",
      "Gamma model clearly does not fit a variable (tab 02. Choice of distribution)."
    ),
    p(
      "Important: the choice of distribution depends on how individuals vary ", 
      em("around the mean of their own experimental treatment", .noWS = "after"),
      span(", not on the overall shape of all values pooled together. ", .noWS = "before"),
      "If a treatment doubles the activity, the pooled values will inevitably ",
      "appear spread out due to the treatment effect itself. This is why tab 02. Choice of distribution ",
      "compares both distributions using the full model. It does not show any treatment p-value, ",
      "so that the test results cannot influence the choice of distribution."
    )
  ),

  stats_section(
    "4. Checking that the model fits",
    p(
      "Instead of a normality test, the module provides diagnostic plots of the ",
      strong("residuals"), " (the part of each value not explained by the model). ",
      span("These are computed as (randomized) quantile residuals (", .noWS = "after"),
      stats_cite("Dunn & Smyth 1996", STATS_DOI[["dunn"]]), span("), which can be ", .noWS = "before"),
      "interpreted in the same way whatever the distribution of the model. ",
      "If the model fits the data appropriately, the points of the Q-Q plot follow ",
      "the diagonal reference line and the residuals have a similar spread ", 
      "(homoscedasticity) in all groups."
    )
  ),

  stats_section(
    "5. Comparing the groups",
    tags$ul(
      tags$li(
        "A ", strong("global test"), " evaluates whether the variable 'Group' has any ",
        "overall effect."
      ),
      tags$li(
        "The tests rely on the number of ", strong("experimental units"), " (tanks, or ",
        "individuals when there is no Tank column), not on the number of individuals ",
        "sampled. Wald F and t tests use a number of ",
        "degrees of freedom equal to the number of experimental units minus the number of groups ",
        "(e.g., 3 groups \u00d7 3 tanks: 9 \u2212 3 = 6 degrees of freedom). ",
        "This is more cautious than the asymptotic tests, which would mistakenly treat the variability ",
        "between tanks as perfectly known."
      ),
      tags$li(
        strong("Pairwise comparisons: "), "each group is then compared with the control ",
        "(or all groups are compared pairwise), applying a correction (adjusted p-value) to account ",
        "for multiple comparisons. Both significant increases and decreases are detected."
      ),
      tags$li(
        "An optional ", strong("permutation test"), " (unchecked by default) re-evaluates ",
        "the global test without assuming a distribution (it only assumes exchangeable ",
        "experimental units). It is a robustness check: if both tests agree, the conclusion ",
        "does not depend on the chosen distribution; if not, the module warns you. ",
        "This permutation test is not required to draw conclusions. It needs at least four ",
        "tanks per group for the pairwise comparisons to reach p < 0.05. With fewer ",
        "tanks, the number of distinct allocations is limited (280 for 3 groups \u00d7 3 tanks). ",
        "In such cases, the module enumerates all possible allocations via an exact test, ",
        "and reports the smallest achievable p-value."
      )
    )
  ),

  stats_section(
    "6. How large is the effect?",
    p(
      "A p-value only indicates how compatible the data are with no effect, not ",
      "how large the effect is. Each comparison is therefore expressed as a ",
      strong("% change vs the control with its confidence interval"),
      " (1 \u2212 \u03b1, i.e., 95% by default)",
      span(": the range of plausible values for the true effect. A wide interval ", .noWS = "before"),
      "means that the effect size is poorly known, usually because of a limited ",
      "number of experimental units (tanks or individuals). The R\u00b2 coefficient ",
      "represents the proportion of variation explained by the group, ",
      "while the ICC (intraclass correlation coefficient) represents the proportion attributable to differences between tanks ",
      span("(", .noWS = "after"), stats_cite("Nakagawa et al. 2017", STATS_DOI[["nakagawa"]]), span(").", .noWS = "before")
    )
  ),

  stats_section(
    "7. How to read the graph",
    p(
      "The recommended graph displays, for each group, the ", strong("mean "),
      strong("estimated by the model along with its confidence interval"),
      " (1 \u2212 \u03b1, 95% by default)",
      span(", shown as a colored point and bar. The individual values (biological ", .noWS = "before"),
      "replicates) can be added next to it. When the sample size is small, displaying ",
      "every observation is highly recommended, because a summary alone does not show ",
      span("how few data there are (", .noWS = "after"), stats_cite("Weissgerber et al. 2015", STATS_DOI[["weissgerber"]]),
      span("). Boxplots (representing the median and quartiles of the individual values) are ", .noWS = "before"),
      "available as an option, though they remain unreliable with fewer than 10 ",
      "values per group."
    )
  ),

  stats_section(
    "8. Unusual values (potential outliers)",
    p(
      "Unusual values are flagged but never removed automatically. A value should ",
      "be excluded only if there is a clear ", strong("biological or technical reason"),
      " to question its validity (e.g., a pipetting error, a degraded sample), never ",
      span("because it is extreme or alters the final statistical result (", .noWS = "after"),
      stats_cite("Daniels et al. 2026", STATS_DOI[["daniels"]]), span("). ", .noWS = "before"),
      "Every data removal must be explicitly justified, and a sensitivity analysis ",
      "should be performed to demonstrate its impact on the conclusions."
    )
  ),

  stats_section(
    "9. Inter-individual variability",
    p(
      "An experimental treatment can alter the degree of variability among individuals ",
      "without changing the mean; such a change can be an early indicator of stress ",
      span("(", .noWS = "after"), stats_cite("Szab\u00f3 et al. 2021", STATS_DOI[["szabo"]]), span("). ", .noWS = "before"),
      "Tab 04. Inter-individual variability tests whether this variability differs between groups."
    )
  ),

  stats_section(
    "10. Influence of protein normalization",
    p(
      "Biochemical variables (e.g., enzyme activities) are routinely normalized by the protein content of the ",
      "extract (e.g., nmol/min/mg protein), which inherently assumes a strict ",
      "proportionality between the two. However, if the protein content itself varies ",
      "significantly between groups, a treatment effect on protein levels may ",
      "artificially appear as an effect on the normalized variable. Consequently, ",
      "the results of the 'Proteins' variable must always be evaluated in ",
      "conjunction with those of the normalized variables."
    )
  ),

  stats_section(
    "11. Analyzing several variables: the risk of false positives",
    p(
      "Each variable is analyzed with its own model. With a significance ",
      "threshold of 0.05 (default; it can be changed in the settings), each test has a 5% risk of detecting an effect that does ",
      "not exist (a ", strong("false positive", .noWS = "after"), span(", or type I error). ", .noWS = "before"),
      "When several variables are analyzed in the same study (e.g., 5 to 12), ",
      "the probability that at least one of them appears significant by chance alone increases; ",
      "this is known as the ", strong("multiple testing"), " problem."
    ),
    p(
      "The comparisons between groups for one variable are already ",
      "corrected (Holm or Tukey adjustment, point 5). Two good practices ",
      "limit the risk of over-interpretation across variables:"
    ),
    tags$ul(
      tags$li(
        "interpret the results with the ", strong("effect sizes and their confidence ",
        "intervals,", .noWS = "after"), " and with the biological consistency between variables, ",
        "rather than relying solely on p-values;"
      ),
      tags$li(
        "if needed, check the optional ", strong("Benjamini-Hochberg correction"),
        " in tab 05. Summary: it controls the false discovery rate (FDR), i.e., the expected ",
        "proportion of false positives among the significant results."
      )
    )
  )
)


stats_outlier_help_ui <- function() div(
  class = "nomenclature-box",
  div(class = "nomenclature-title", "Potential outliers: removal is optional"),
  p(
    "The values marked ", strong("Yes"), " in the column ", strong("Potential outlier"),
    " have a quantile residual beyond \u00b1 ", STATS_EXTREME_RESIDUAL,
    span(": they are unusual for the fitted model. Removing them is ", .noWS = "before"),
    HTML("<strong>optional</strong>. A value should only be removed if a "),
    strong("biological or technical reason"), " calls into question the ",
    "plausibility of the result, never because it is extreme, increases the ",
    "variability or changes the significance. Document ",
    "every removal: the sensitivity analysis below shows its impact."
  ),
  tags$details(
    tags$summary(strong("Examples of valid reasons (click to expand)")),
    p(strong("Technical reasons:")),
    tags$ul(
      tags$li("Pipetting error or bubble in a well, noted during the assay."),
      tags$li("Poor agreement between technical replicates (e.g., coefficient of variation, CV, > 15-20% between wells of the same sample)."),
      tags$li("Absorbance outside the range of the calibration curve, or below the limit of quantification."),
      tags$li("Abnormally low protein concentration, artificially inflating a specific activity (activity per mg protein)."),
      tags$li("Degraded sample: accidental thawing, broken cold chain, excessive storage time."),
      tags$li("Reagent problem, drifting blank, plate edge effect."),
      tags$li("Data entry error (unit, decimal separator, sample inversion).")
    ),
    p(strong("Biological reasons:")),
    tags$ul(
      tags$li(
        "Physiological state outside the scope of the study (e.g., spawning individual; ",
        "dead or dying individual at the time of sampling due to handling)."
      ),
      tags$li(
        "Dissection error: wrong tissue sampled, or sample containing a tissue ",
        "other than the targeted one (e.g., digestive gland mixed with gonad)."
      )
    ),
    p(strong("Invalid reasons: "), "the value 'looks too high/low', increases the variability, or prevents/creates a significant result.")
  )
)


stats_reading_help_ui <- function() div(
  class = "nomenclature-box",
  div(class = "nomenclature-title", "How to read these results"),
  tags$ol(
    tags$li(
      strong("Global test: "), "does the group have an effect at all? It is ",
      "written ", code("F(df1, df2) = value, p = ..."), span(": df1 = number of ", .noWS = "before"),
      "groups - 1; df2 = number of experimental units (tanks, or biological ",
      "replicates without tanks) - number of groups. p < \u03b1 (0.05 by default) = significant effect."
    ),
    tags$li(
      strong("Pairwise comparisons: "), "which groups differ? Read the ",
      strong("Change (%)"), " and its confidence interval (CI), which shows the size ",
      "of the effect. Use the adjusted p-value to decide on significance. The CIs are ",
      "simultaneous (Tukey or Bonferroni) and slightly more conservative than the ",
      "Holm-adjusted p-values, so a significant comparison can have a CI that just ",
      "includes 0%. The p-values are adjusted because several comparisons are made."
    ),
    tags$li(
      strong("Effect sizes: "), "how large is the effect? ",
      strong("R\u00b2 marginal"), " = proportion of the total variance of the ",
      "variable explained by the group (0.43 = 43%). ",
      strong("ICC"), " (intraclass correlation coefficient) = proportion of the variance not explained by the group ",
      "that is due to differences between tanks (0.25 = 25%; the rest is ",
      "due to differences between individuals of the same tank)."
    ),
    tags$li(
      strong("Permutation test (optional): "), "a check that does not depend on the ",
      "distribution, useful when the distribution diagnostics are borderline. If it ",
      "agrees with the model, the conclusion does not depend on the distribution; if not, report both and ",
      "interpret with caution. The tank effect itself is handled by the random ",
      "effect of the model (see the ICC), not by this test."
    )
  ),
  p(
    strong("Global test vs pairwise comparisons: "), "they answer different questions and ",
    "can occasionally disagree. A significant global test without any ",
    "significant comparison means that the groups differ overall, but no ",
    "single comparison is strong enough after correction for multiple ",
    "comparisons. A significant comparison with a non-significant global test ",
    "means that one group differs from the reference, but the effect is ",
    "diluted among all groups in the global test. To show the significant differences only ",
    "when the global test is significant (more conservative), check the ",
    "corresponding option above the graph."
  )
)


stats_tab_ui <- function(example = FALSE) tabPanel(
  "Statistical models",

  br(),

  h1("Statistical models"),

  p(
    "Comparison of groups for each variable, ",
    "with a generalized linear (mixed) model: Group as a fixed effect, ",
    "Tank as a random effect when a Tank column is provided. See tab ",
    strong("00. Statistical strategy"), " for the justification of every step."
  ),

  div(class = "settings-below-tabs", conditionalPanel(
    condition = "output.stats_has_data && ['00. Statistical strategy', '06. Figure composer'].indexOf(input.stats_tabs) < 0",
    div(
      class = "formula-box settings-compact",
      fluidRow(
        column(3, selectInput("stats_variable", "Variable", choices = character(0))),
        column(3, class = "settings-shift", radioButtons(
          "stats_comparisons", "Pairwise comparisons",
          choices = c("All pairs" = "all", "Each group vs reference" = "reference"),
          selected = "reference"
        )),
        column(3, conditionalPanel(
          condition = "input.stats_comparisons == 'reference'",
          selectInput("stats_reference", "Reference group", choices = character(0))
        )),
        column(3, selectInput("stats_alpha", "Significance threshold (\u03b1)", choices = UNI_ALPHA_CHOICES,
                              selected = "0.05"))
      ),
      fluidRow(
        column(3, radioButtons(
          "stats_variance_model", "Dispersion of the model",
          choices = c("Common to all groups" = "common", "One per group" = "condition"),
          selected = "common"
        )),
        column(3, checkboxInput("stats_robustness", "Permutation test (robustness check)", value = FALSE)),
        column(6, conditionalPanel(
          condition = "output.stats_has_tank",
          checkboxInput(
            "stats_ignore_tank",
            "Ignore the tank effect (only if justified before the analysis: risk of pseudoreplication)",
            value = FALSE
          )
        ))
      )
    )
  )),

  bs4Dash::tabsetPanel(

    id = "stats_tabs",
    selected = "01. Data Import",

    tabPanel("00. Statistical strategy", br(), stats_strategy_ui()),

    ## Tab 01 - Data import ---------------------------------------------------

    tabPanel(
      "01. Data Import",

      br(),

      div(
        class = "nomenclature-box",
        div(class = "nomenclature-title", "Table format"),
        tags$ul(
          tags$li(strong("Column "), code("Sample"), span(": individual identifier (one row per individual, i.e., per biological replicate).", .noWS = "before")),
          tags$li(strong("Column "), code("Group"), " (or ", code("Groupe"), span(", ", .noWS = "before"), code("Condition"), " or ", code("Site"), span(", used in this order of priority): group of the individual, i.e., the experimental condition (e.g., ", .noWS = "before"),
                  code("Control"), span(", ", .noWS = "before"), code("Exposed"), span(") or sampling site / station.", .noWS = "before")),
          tags$li(
            strong("Column "), code("Tank"), " (OPTIONAL): tank name (e.g., ",
            code("T1"), span("). Provide it when individuals were kept in tanks: the tank effect is ", .noWS = "before"),
            "then included in the model. Omit it when there are no tanks (e.g., individuals ",
            "collected in the field). Each tank name must belong to a single group."
          ),
          tags$li(
            strong("Following columns: "), "one column per variable, one numeric value per cell. ",
            "Values must be strictly positive: negative or zero values are replaced by NA (and listed)."
          ),
          tags$li(strong("Missing values: "), "empty cell or ", code("NA"), span(".", .noWS = "before")),
          tags$li(
            strong("File formats: "), code(".csv"), " / ", code(".txt"), " (separator ", code(";"), span(", ", .noWS = "before"),
            code(","), " or tab; decimal comma or point) or ", code(".xlsx"), " / ", code(".xls"),
            " (first sheet). Columns can be in any order."
          ),
          tags$li(
            strong("Units: "), "each variable calculated by a BEATOX module keeps the unit of that module ",
            "(see the table below); write the unit in your own notes or in ",
            "the column name (e.g., ", code("CAT_U_mg"), span("), since the graphs use the column name.", .noWS = "before")
          )
        ),
        check_details("Units of the results of the BEATOX modules", units_table_ui()),
        p(strong("Example (with tanks):")),
        tableOutput("stats_example_format")
      ),

      if (example) example_files_note(EXAMPLE_SETTINGS$stats_file),
      div(class = "input-third", fileInput("stats_data_file", "Upload the data table", accept = c(".csv", ".txt", ".tsv", ".xlsx", ".xls"))),
      uiOutput("stats_import_status"),
      hr(),
      h2("Experimental design"),
      p(style = "font-size: 0.9em;", em(
        "N values: number of biological replicates with a value for each ",
        "variable (missing values excluded)."
      )),
      DTOutput("stats_design_table"),
      hr(),
      h2("Invalid values replaced by NA"),
      DTOutput("stats_replaced_table"),
      hr(),
      h2("Imported data"),
      DTOutput("stats_data_table")
    ),

    ## Tab 02 - Choice of the distribution ------------------------------------

    tabPanel(
      "02. Choice of distribution",

      br(),

      div(
        class = "nomenclature-box",
        div(class = "nomenclature-title", "Choosing a probability distribution: why and how?"),
        p(
          "A statistical model has two parts: (1) the ", strong("mean"), " of each ",
          "group (and the tank effect, if any), and (2) a ", strong("probability "),
          strong("distribution"), " that describes how the individual values vary ",
          "around the mean of their group. Two probability distributions are ",
          "compared here:"
        ),
        tags$ul(
          tags$li(
            strong("Gaussian (normal) distribution: "), "symmetric and bell-shaped; ",
            "it can take on any value, including negative values. Its variance remains the same ",
            "regardless of the mean. It is used with the ", HTML("<strong>identity link</strong>: the model describes the mean itself, and the effect of a group "),
            "is a difference between means (e.g., +3.2 units vs control)."
          ),
          tags$li(
            strong("Gamma distribution: "), "defined only for strictly positive ",
            "values; right-skewed (a longer tail toward high values). Its standard ",
            "deviation is proportional to the mean, i.e., the coefficient of variation ",
            "(CV = SD / mean) is constant. This is the usual behavior of enzyme ",
            "activities and concentrations of biomolecules. It is used with the ", HTML("<strong>log link</strong>: the model describes the logarithm of the mean, so the effect of a "),
            "group is a ratio of means (e.g., \u00d71.45, i.e., +45% vs control). ",
            "The data themselves are not log-transformed."
          )
        ),
        p(strong("Decision rule:")),
        tags$ol(
          tags$li(
            "The Gamma distribution is chosen ", strong("in advance"), " for every ",
            "variable, because it matches the nature of these data. Using the ",
            "same model for a given variable in every study keeps the ",
            "results comparable between studies."
          ),
          tags$li(
            "The Gaussian distribution is used instead ", strong("only if the Gamma "),
            strong("model clearly does not fit the data"), " (column 'Clear misfit' = Yes, ",
            "confirmed by the diagnostic plots), and the reason must be stated in ",
            "the justification box."
          ),
          tags$li(
            HTML("<strong>No p-value is shown in this tab</strong>, so that the "),
            "choice cannot be influenced, even unintentionally, by the result."
          )
        )
      ),

      h3("Fit indicators"),
      DTOutput("stats_choice_table"),
      div(
        class = "nomenclature-box",
        div(class = "nomenclature-title", "Definition of the fit indicators"),
        tags$ul(
          tags$li(
            strong("AIC (Akaike information criterion): "), "measures how well a model ",
            "describes the data, while taking into account a penalty based on the number ",
            "of its parameters. ", strong("The lower the AIC, the better the model fits the data."),
            " The value itself has no meaning: only the difference between models fitted ",
            "to the same data matters."
          ),
          tags$li(
            strong("Delta AIC: "), "AIC of the model minus the lowest AIC of the two ",
            "models (0 = best-fitting model). Delta AIC < 2: both distributions fit ",
            "equally well; 2-10: the data favor the model with the lower AIC; > 10: ",
            "strong support for the model with the lower AIC."
          ),
          tags$li(
            strong("Why the AIC is not the decision rule: "), "with 5-15 values per ",
            "group, the AIC can change a lot because of one or two values, so the ",
            "'best' distribution could change from one study to another and results ",
            "would no longer be comparable. The AIC is used as supporting information: ",
            "a large Delta AIC for the Gamma model (> 10) together with clearly bad ",
            "diagnostic plots supports a switch to the Gaussian model."
          ),
          tags$li(
            strong("Converged: "), "whether the fitting algorithm found a stable ",
            "solution. 'No' = the results of this model are not reliable."
          ),
          tags$li(
            strong("Residual skewness: "), "asymmetry of the quantile residuals (see ",
            "the diagnostic plots). 0 = symmetric, as expected if the model fits; ",
            "> 0 = too many unexpectedly high values; < 0 = too many unexpectedly low ",
            "values. |skewness| > ", STATS_MISFIT_SKEW, " = strong asymmetry."
          ),
          tags$li(
            strong("p (KS): "), "Kolmogorov-Smirnov test comparing the quantile ",
            "residuals with the standard normal distribution expected if the model ",
            "fits. p < ", STATS_MISFIT_KS_P, " = clear mismatch. With few values this ",
            "test has little power: a high p-value does not prove that the model fits."
          ),
          tags$li(
            strong(paste0("N residuals beyond \u00b1 ", STATS_EXTREME_RESIDUAL, ": ")), "number of ",
            "values that are unusual for the model (potential outliers, see tab 03. Comparison of groups)."
          ),
          tags$li(
            strong("Clear misfit: "), "'Yes' if the model did not converge, |skewness| > ",
            paste0(STATS_MISFIT_SKEW, " or p (KS) < ", STATS_MISFIT_KS_P, ". These indicators "),
            "point to a problem; the diagnostic plots confirm it."
          )
        )
      ),
      br(),
      uiOutput("stats_choice_suggestion"),

      h3("Diagnostic plots"),
      div(
        class = "nomenclature-box",
        div(class = "nomenclature-title", "How to read the diagnostic plots (one row per distribution)"),
        p(
          "The plots use ", HTML("<strong>quantile residuals</strong>: each value is "),
          "converted into a score that says how unusual it is for the model. If ",
          "the model is adequate, these scores behave like a standard normal ",
          "distribution (mostly between -2 and +2), whatever the distribution."
        ),
        tags$ul(
          tags$li(
            strong("Q-Q plot: "), "the points should follow the blue diagonal ",
            "line. A curved (banana-shaped) pattern of points indicates ",
            "asymmetric data that the model does not describe well; a few points far ",
            "from the line at the ends are unusual values."
          ),
          tags$li(
            strong("Residuals per group: "), "the clouds of points should be ",
            "centered on 0 and have a similar spread in every group. If the ",
            "residuals of one group are much more spread out than the others, the ",
            "individual values of this group vary more around their mean than the ",
            "model assumes (different inter-individual variability, see tab 04. Inter-individual variability). ",
            "Points beyond the red dotted lines (\u00b1 ",
            STATS_EXTREME_RESIDUAL, span(") are potential outliers and are labeled.", .noWS = "before")
          ),
          tags$li(
            strong("Observed vs predicted: "), "each point is an individual; ",
            "the model predicts the mean of its group (and tank), so the points ",
            "form vertical columns. They should be spread evenly on both sides of ",
            "the diagonal. Small deviations are normal with few biological replicates."
          )
        ),
        p(
          "Compare the diagnostic plots of the two distributions (upper row: ",
          "Gaussian; lower row: Gamma): keep the Gamma model unless its plots look ",
          strong("clearly"), " worse than those of the Gaussian model."
        )
      ),
      hover_plot_output("stats_choice_plot", height = "1150px"),
      figure_download_ui("stats_choice_plot_dl"),
      br(),

      h3("Distribution used for this variable"),
      fluidRow(
        column(5, radioButtons("stats_family", NULL, choices = STATS_FAMILIES, selected = STATS_DEFAULT_FAMILY)),
        column(7, textAreaInput(
          "stats_family_justification",
          "Justification (required when deviating from the default Gamma model)",
          value = "", rows = 3, width = "100%",
          placeholder = "e.g., clear misfit of the Gamma model: strongly left-skewed residuals (see Q-Q plot)"
        ))
      ),
      uiOutput("stats_family_status")
    ),

    ## Tab 03 - Comparison of the conditions ----------------------------------

    tabPanel(
      "03. Comparison of groups",

      br(),
      stats_reading_help_ui(),
      hr(),
      h2("Summary of the statistical results", class = "section-toggle"),
      uiOutput("stats_decision"),
      hr(),
      h2("Graph"),
      uiOutput("stats_plot_legend"),
      graph_style_ui(
        "stats_", colour_note = paste0(
          "The colors of the groups apply to every graph of this module (tabs 02, 03 and 04) ",
          "and to the exported graphs."
        ),
        options = graph_fold(
          "Type of graph and values shown", open = TRUE,
          fluidRow(
            column(4, radioButtons(
              "stats_plot_type", "Type of graph",
              choices = c("Model mean and CI (recommended)" = "dots",
                          "Boxplot" = "box"),
              selected = "dots"
            ),
            radioButtons("stats_letter_order", "Order of the letters", choices = LETTER_ORDER_CHOICES,
                         selected = "mean")),
            column(8, checkboxInput("stats_show_points", "Show individual values (biological replicates)", TRUE),
                   checkboxInput("stats_show_stats", "Show the result of the global test above the graph", TRUE),
                   checkboxInput("stats_show_brackets", "Show the significant differences (letters / stars)", TRUE),
                   checkboxInput("stats_protected", "Show the differences only if the global test is significant", FALSE))
          )
        )
      ),
      hover_plot_output("stats_boxplot", height = "620px"),
      br(),
      figure_download_ui("stats_boxplot_dl"),
      h3("Descriptive statistics and model estimates"),
      DTOutput("stats_descriptive_table"),
      hr(),
      h2("Global test and effect sizes"),
      DTOutput("stats_global_table"),
      hr(),
      h2("Pairwise comparisons"),
      p(style = "font-size: 0.9em;", em(
        "Change (%): difference between the model means relative to the first group of the ",
        "comparison, with its confidence interval."
      )),
      uiOutput("stats_comparison_method"),
      DTOutput("stats_pairwise_table"),
      uiOutput("stats_robustness_ui"),
      hr(),
      h2("Values used and potential outliers"),
      stats_outlier_help_ui(),
      br(),
      DTOutput("stats_values_table"),
      br(),
      actionButton("stats_remove_values", "Remove selected values", class = "btn-remove"),
      actionButton("stats_undo_values", "Undo last removal", class = "btn-undo"),
      actionButton("stats_restore_values", "Restore all values of this variable", class = "btn-undo"),
      br(), br(),
      textInput("stats_removal_reason", "Reason for the removal (recorded in the export)", value = "",
                width = "100%", placeholder = "e.g., absorbance below the limit of quantification"),
      uiOutput("stats_sensitivity_ui"),
      h3("Removed values (all variables)"),
      DTOutput("stats_excluded_table")
    ),

    ## Tab 04 - Variability ---------------------------------------------------

    tabPanel(
      "04. Inter-individual variability",
      br(),
      p(
        "A change in inter-individual variability (an increase or decrease) may be an ",
        "early sign of disruption, even when the mean remains unchanged. The model from ",
        "tab 03. Comparison of groups is refitted with a dispersion parameter for each group. The ",
        "measure of variability depends on the distribution chosen in tab 02. Choice of distribution: the ",
        strong("coefficient of variation (CV = standard deviation / mean)"), " with the ",
        "Gamma model; the ", strong("standard deviation (SD)"), " with the Gaussian model. ",
        "When individuals are kept in tanks, this refers to inter-individual variability within the tanks."
      ),
      p(
        "For reliable estimates, we recommend at least 4 degrees of freedom within each ",
        "group (e.g., 5 individuals, or 3 tanks \u00d7 3 individuals: (3 \u2212 1) \u00d7 3 = 6) and, ",
        "when individuals are kept in tanks, at least 2 individuals per tank (a tank ",
        "containing a single individual provides no information on inter-individual ",
        "variability). The module warns when there are fewer than 4."
      ),
      uiOutput("stats_variability_ui"),
      div(
        class = "nomenclature-box",
        div(class = "nomenclature-title", "How to read these results"),
        tags$ol(
          tags$li(
            strong("Global test: "), "p < \u03b1 (0.05 by default) means that at least one group has an ",
            "inter-individual variability different from the others."
          ),
          tags$li(
            strong("Table: "), "the observed variability of each group (CV or SD, ",
            "computed directly on the values) and the variability estimated by the model ",
            "(within tanks when the tank effect is modeled) with its confidence interval."
          ),
          tags$li(
            strong("Graph (default): "), "the variability of each group (point) ",
            "and its confidence interval (bar). The comparisons follow the option ",
            strong("Pairwise comparisons"), " chosen above. ", em("Each group vs reference"),
            span(": the dashed line is the variability of the reference group, and a star marks ", .noWS = "before"),
            "a group whose variability differs significantly from it. ", em("All pairs"),
            span(": brackets with stars mark the pairs of groups whose variability differs ", .noWS = "before"),
            "significantly (see the table below)."
          ),
        )
      ),
      DTOutput("stats_variability_table"),
      br(),
      hover_plot_output("stats_variability_plot", height = "520px"),
      figure_download_ui("stats_variability_plot_dl"),
      br(),
      h3("Pairwise comparisons of the variability"),
      uiOutput("stats_variability_method"),
      DTOutput("stats_variability_ratio_table")
    ),

    ## Tab 05 - Summary -------------------------------------------------------

    tabPanel(
      "05. Summary",
      br(),
      h2("Summary of the analyses"),
      p(
        "Each variable is analyzed with its own distribution (tab 02. Choice of distribution) and its own removed values, ",
        "using the common parameters above."
      ),
      checkboxInput(
        "stats_fdr",
        "Benjamini-Hochberg correction across the panel of variables (false discovery rate)",
        value = FALSE
      ),
      div(class = "table-open", DTOutput("stats_summary_table")),
      br(),
      p(em("The graphs of all variables can be downloaded in tab 07. Export, ",
           "or combined into one figure in tab 06. Figure composer.")),
      hr(),
      h2("Model log"),
      p(
        "Distribution used for each variable, fit indicators and justification of any ",
        "deviation from the default. This log is exported with the results and documents the analysis. ",
        "Accumulated over several studies, it will allow the laboratory to re-evaluate the default ",
        "distribution of each variable."
      ),
      DTOutput("stats_model_log_table"),
      hr(),
      h2("Individuals flagged for several variables"),
      p(
        "An individual flagged as a potential outlier for several variables points to an ",
        "atypical individual or a sample preparation problem rather than a single measurement error."
      ),
      DTOutput("stats_profile_table")
    ),

    ## Tab 06 - Figure composer -----------------------------------------------

    tabPanel("06. Figure composer", figure_composer_ui("stats_")),

    ## Tab 07 - Export --------------------------------------------------------

    tabPanel(
      "07. Export",
      br(),
      h2("Export results"),
      checkboxGroupInput(
        "stats_export_sheets",
        "Sheets to export (each sheet gathers all variables)",
        choices = c(
          "Imported Data" = "data",
          "Experimental Design" = "design",
          "Invalid Values (replaced by NA)" = "replaced",
          "Removed Values" = "excluded",
          "Model Log" = "modellog",
          "Summary (all variables)" = "summary",
          "Descriptive Statistics and Estimates" = "descriptive",
          "Global Tests and Effect Sizes" = "global",
          "Pairwise Comparisons" = "pairwise",
          "Permutation Tests" = "permutation",
          "Inter-individual Variability" = "variability",
          "Individuals Flagged" = "profile",
          "Analysis Parameters" = "parameters"
        ),
        selected = c("modellog", "summary", "descriptive", "global", "pairwise",
                     "permutation", "variability", "parameters")
      ),
      download_location_note(),
      downloadButton("stats_download_results", "Download selected results"),
      hr(),
      h2("Export graphs"),
      p(
        "Graphs of all the variables, drawn with the current parameters: ",
        "distribution chosen in tab 02. Choice of distribution, removed values, reference group, type of ",
        "comparisons, graph options and titles of tab 03. Comparison of groups, and colors of the groups."
      ),
      checkboxGroupInput(
        "stats_export_graphs",
        "Graphs to include",
        choices = c(
          "Diagnostic plots of the distributions (tab 02. Choice of distribution)" = "diagnostic",
          "Comparison of groups (tab 03. Comparison of groups)" = "main",
          "Inter-individual variability (tab 04. Inter-individual variability)" = "variability"
        ),
        selected = c("diagnostic", "main", "variability")
      ),
      fluidRow(
        column(6,
          downloadButton("stats_download_graphs_pdf", "Download all graphs (PDF, one page per graph)")
        ),
        column(6,
          downloadButton("stats_download_graphs_png", "Download all graphs (PNG, 300 DPI, ZIP folder)")
        )
      )
    )
  )
)
