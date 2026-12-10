# Launch the BEATOX application

Opens the BEATOX Shiny application, which processes microplate data of
biochemical assays (proteins, catalase, AChE, GST, SOD, LOOH) from the
plate layout to the statistical comparison of experimental conditions.

## Usage

``` r
run_app(
  launch.browser = TRUE,
  example = FALSE,
  modules = beatox_modules(),
  ...
)
```

## Arguments

- launch.browser:

  Logical. Open the application in the default web browser (default)
  rather than in the RStudio viewer.

- example:

  Logical. Open the application with the example dataset already loaded
  (see
  [`beatox_example()`](https://colleenguinle.github.io/BEATOX/reference/beatox_example.md)).

- modules:

  List of the modules of the application, in the order of the sidebar
  (default: all the modules of the package, see
  [`beatox_modules()`](https://colleenguinle.github.io/BEATOX/reference/beatox_modules.md)).
  Modules can be removed, reordered or added (see
  [`beatox_module()`](https://colleenguinle.github.io/BEATOX/reference/beatox_module.md)
  and
  [`add_beatox_module()`](https://colleenguinle.github.io/BEATOX/reference/add_beatox_module.md)).

- ...:

  Other arguments passed to
  [`shiny::runApp()`](https://rdrr.io/pkg/shiny/man/runApp.html), e.g.,
  `port` or `host`.

## Value

Called for its side effect (runs the application). Returns invisibly
when the application is closed.

## Examples

``` r
if (interactive()) {
  run_app()
}
```
