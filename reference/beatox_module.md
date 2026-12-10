# Define a module of the BEATOX application

Creates the description of a module (one tab of the sidebar) of the
application. A module is made of a user interface, a server and,
optionally, a function that writes the R code reproducing its results (R
code module). Modules are independent: they share information only
through the `context` passed to their server.

## Usage

``` r
beatox_module(
  id,
  label,
  ui,
  server = NULL,
  rcode = NULL,
  icon = "vial",
  description = NULL
)
```

## Arguments

- id:

  Unique identifier of the module (letters, digits and underscores,
  e.g., `"cs"` for a citrate synthase module). It is used as tab name
  and as name of the module in the analysis log.

- label:

  Label of the module in the sidebar (e.g.
  `"Citrate synthase activity"`).

- ui:

  Function `function(example)` returning the content of the tab (Shiny
  tags). `example` is `TRUE` when the application is opened with the
  example dataset.

- server:

  Function `function(input, output, session, context)` running the
  server logic of the module (or `NULL` for a page without server). The
  value it returns is stored in `context$results[[id]]`, so that the
  following modules can use it. `context` is an environment with:

  - `example`: `TRUE` in example mode;

  - `log`: the analysis log. Register the parameters of the current
    results with `context$log$register(id, function() list(...))`
    (return `NULL` while the module has not been calculated) to include
    the module in the R script;

  - `proteins`: reactive with the protein concentrations calculated in
    the Proteins module (`NULL` until they are calculated), used to
    normalize activities or concentrations;

  - `results`: list of the values returned by the servers of the modules
    placed before this one. For a server written as a Shiny module (with
    [`shiny::moduleServer()`](https://rdrr.io/pkg/shiny/man/moduleServer.html)),
    create the identifiers of the inputs and outputs of `ui` with
    `shiny::NS(id)`.

- rcode:

  Function `function(state, example, states)` returning the R code of
  the module as a character string (or `NULL`: the module is not
  included in the R script). `state` is the list registered in the
  analysis log, `example` is `TRUE` in example mode, and `states` the
  list of the states of all the modules. Section titles written as
  `"# {N}. Title ----"` are numbered automatically.

- icon:

  Name of a Font Awesome icon for the sidebar (see
  [`shiny::icon()`](https://rdrr.io/pkg/shiny/man/icon.html)).

- description:

  Short description of the module (printed with the module object).

## Value

An object of class `beatox_module`.

## See also

[`beatox_modules()`](https://colleenguinle.github.io/BEATOX/reference/beatox_modules.md),
[`add_beatox_module()`](https://colleenguinle.github.io/BEATOX/reference/add_beatox_module.md),
[`run_app()`](https://colleenguinle.github.io/BEATOX/reference/run_app.md).

## Examples

``` r
hello <- beatox_module(
  id = "hello",
  label = "Hello",
  ui = function(example) shiny::tagList(shiny::h1("Hello"), shiny::textOutput("hello_text")),
  server = function(input, output, session, context) {
    output$hello_text <- shiny::renderText("A new module of BEATOX.")
  }
)
mods <- add_beatox_module(beatox_modules(), hello, after = "looh")
if (interactive()) run_app(modules = mods)
```
