# Calculate the IBR-T index from the results of the statistical models

Integrates the variables that differ significantly from the reference
condition into one index per condition, following Catteau et al. (2023),
with the selection of the variables based on statistical significance
(adjusted p-value of the comparison with the reference condition lower
than `alpha`) instead of predefined threshold values.

## Usage

``` r
ibrt_calculate(results, reference, alpha = STATS_DEFAULT_ALPHA)
```

## Arguments

- results:

  Named list of results of the statistical analysis, one per variable
  (element `results` of
  [`beatox_stats()`](https://colleenguinle.github.io/BEATOX/reference/beatox_stats.md)).

- reference:

  Name of the reference condition (control).

- alpha:

  Significance threshold used to select the variables.

## Value

A list with `indices` (one row per variable and condition: model mean,
Y, A, adjusted p-value, selection), `ibrt` (one row per condition:
number and names of the selected variables and IBR-T), `excluded`
(variables that could not be used, with the reason) and `warnings`.

## References

Catteau A et al. (2023) Journal of Environmental Management 341:118049.
Sanchez W et al. (2013) Environmental Science and Pollution Research
20:2721-2725.
