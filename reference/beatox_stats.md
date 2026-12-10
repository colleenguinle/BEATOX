# Statistical comparison of experimental conditions

Runs the analysis of the Statistical models module for every variable of
a data table (one row per individual, columns `Sample`, `Group` (or
`Groupe`, `Condition` or `Site`), optional `Tank`, one column per
biological response).

## Usage

``` r
beatox_stats(
  data_file,
  reference = NULL,
  families = NULL,
  comparisons = c("reference", "all"),
  alpha = STATS_DEFAULT_ALPHA,
  robustness = FALSE,
  ignore_tank = FALSE,
  variance_model = c("common", "condition"),
  exclusions = NULL,
  fdr = FALSE
)
```

## Arguments

- data_file:

  Path of the data table (.csv, .txt, .xlsx, .xls).

- reference:

  Reference condition (default: first condition of the table).

- families:

  Named character vector: distribution of each biological response
  (`"gamma"` or `"gaussian"`); responses not listed use the default
  (`"gamma"`).

- comparisons:

  `"reference"` (each condition vs the reference, Holm) or `"all"` (all
  pairs, Tukey).

- alpha:

  Significance threshold.

- robustness:

  Run the permutation test (robustness check).

- ignore_tank:

  Ignore the tank effect.

- variance_model:

  `"common"` or `"condition"` (one dispersion per condition).

- exclusions:

  Data frame of the values removed, with the columns `Sample` and
  `Variable` (and optionally `Row_ID`, the row of the individual in the
  table, used when Sample names are duplicated).

- fdr:

  Add the Benjamini-Hochberg correction across responses to the summary
  table.

## Value

An object of class `beatox_stats` with `data` (imported table),
`results` (one analysis per variable, see
[`ibrt_calculate()`](https://colleenguinle.github.io/BEATOX/reference/ibrt_calculate.md)),
`summary` and the parameters.
