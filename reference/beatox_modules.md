# Modules of the BEATOX application

Returns the list of the modules of the application, in the order of the
sidebar. It can be modified (modules added, removed or reordered) and
passed to
[`run_app()`](https://colleenguinle.github.io/BEATOX/reference/run_app.md).

## Usage

``` r
beatox_modules()
```

## Value

A named list of `beatox_module` objects.

## See also

[`beatox_module()`](https://colleenguinle.github.io/BEATOX/reference/beatox_module.md),
[`add_beatox_module()`](https://colleenguinle.github.io/BEATOX/reference/add_beatox_module.md).

## Examples

``` r
names(beatox_modules())
#> [1] "proteins"     "catalase"     "sod"          "gst"          "ache"        
#> [6] "looh"         "univariate"   "stats"        "multivariate"
# application without the statistical modules
mods <- beatox_modules()[c("proteins", "catalase", "gst", "sod", "ache", "looh")]
if (interactive()) run_app(modules = mods)
```
