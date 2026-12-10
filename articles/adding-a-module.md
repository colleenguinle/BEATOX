# Adding a module to BEATOX

BEATOX is built from independent modules: one module per biochemical
endpoint (Proteins, CAT activity, GST activity, etc.), plus the
Univariate tests, Statistical models and Multivariate analyses modules.
The sidebar, the tabs and the R code page are all generated from the
list of modules returned by
[`beatox_modules()`](https://colleenguinle.github.io/BEATOX/reference/beatox_modules.md).
To process a new biomarker, you add a new module; the existing modules
do not need to be changed.

``` r

library(BEATOX)
names(beatox_modules())
#> [1] "proteins"     "catalase"     "sod"          "gst"          "ache"        
#> [6] "looh"         "univariate"   "stats"        "multivariate"
```

This vignette offers two routes:

- **Route A: a new enzyme activity measured by kinetics in microplates**
  (for example citrate synthase, glutathione reductase or glutathione
  peroxidase). You copy the AChE module and change its settings. No
  knowledge of Shiny is needed. This is the most common case.
- **Route B: any other type of assay** (calibration curve, end-point
  reading, cuvettes, bioassays, etc.). You write the module yourself,
  following the structure of the existing modules. This requires some
  experience with Shiny.

Throughout this vignette, the citrate synthase (CS) assay is used as an
example. Its values (wavelength, volumes, units) are given for
illustration only: replace them with those of your own protocol.

## Before you start

You need:

1.  **R** and **RStudio**.
2.  On Windows, **Rtools**
    (<https://cran.r-project.org/bin/windows/Rtools/>), which is needed
    to build packages.
3.  The **devtools** package: `install.packages("devtools")`.
4.  A copy of the source code of BEATOX on your computer. The simplest
    way is to fork the repository on GitHub (button **Fork**), then
    clone your fork with GitHub Desktop (**File \> Clone repository**).
    You can also download the source code as a zip file from the GitHub
    page (button **Code \> Download ZIP**), but you will not be able to
    propose your module to the package from a zip file.

Then open the file `BEATOX.Rproj` in RStudio. All the commands below are
run in the R console of this project.

### The working loop

Each time you change a file, run:

``` r

devtools::load_all()   # loads your version of the package (no installation)
run_app()              # opens the application to check your changes
```

When everything works:

``` r

devtools::document()   # updates NAMESPACE and the help files
devtools::test()       # runs the automated tests
devtools::check()      # complete check of the package
```

`devtools::check()` should end with 0 errors and 0 warnings.

## Route A: a new enzyme activity in microplates (copy of the AChE module)

The AChE and GST modules use the same calculation (linear regression of
each well over a regression window, blank correction, activity
calculated from the molar extinction coefficient ε, specific activity).
Only their settings and their help texts differ. A new enzyme measured
in the same way only needs a copy of one of them. Start from the AChE
module if your assay, like the CS assay, uses DTNB read at 412 nm;
otherwise, start from either module.

### A1. Copy the three files of the AChE module

In the `R/` folder, copy and rename these files:

| Copy | Rename the copy to | Content |
|----|----|----|
| `R/fct_ache.R` | `R/fct_cs.R` | Settings of the assay and pipeline function |
| `R/ui_ache.R` | `R/ui_cs.R` | User interface (tabs, help texts) |
| `R/server_ache.R` | `R/server_cs.R` | Server (calculations in the application) |

### A2. Rename the identifiers in the copies

Open each of the three new files and use **Edit \> Replace and Find**
(Ctrl+F) with **Match case** ticked. Replace, in this order:

| Find                       | Replace with       |
|----------------------------|--------------------|
| `ACHE_ASSAY`               | `CS_ASSAY`         |
| `ache_tab_ui`              | `cs_tab_ui`        |
| `ache_module_server`       | `cs_module_server` |
| `"ache"` (with the quotes) | `"cs"`             |
| `fct_ache`                 | `fct_cs`           |
| `beatox_ache`              | `beatox_cs`        |
| `AChE`                     | `CS`               |

Do not replace `ache` alone: it would also change words such as
“attached”.

### A3. Enter the settings of your assay

At the top of `R/fct_cs.R`, the list `CS_ASSAY` holds the default
parameters of the assay. The user can change most of them in the
application, but these values are the defaults:

``` r

CS_ASSAY <- list(
  id = "cs",                          # identifier of the module
  name = "CS",                        # short name, used in column names
  tab = "CS activity",                # name of the module in the sidebar
  reference = "Srere, 1969",          # reference of the method
  ref_key = "srere",                  # key of the reference (step A5)
  wavelength = 412,                   # nm
  window_start = 0,                   # regression window (min): by default,
  window_end = 5,                     # the kinetic reading period of the protocol
  epsilon = 13.6,                     # molar extinction coefficient (mM-1 cm-1)
  path = 0.8,                         # optical path length in the well (cm)
  total_volume = 300,                 # total reaction volume in the well (µL)
  activity_unit = "nmol TNB/min/mL",
  specific_unit = "nmol TNB/min/mg protein",
  sample_volume = 5                   # volume of extract per well (µL)
)
```

Also update the title and the description of `beatox_cs()` (the lines
starting with `#'`) below this list.

### A4. Adapt the help texts

`R/ui_cs.R` still contains the texts of the AChE assay. Search for these
words and rewrite the corresponding sentences for your assay:

- `Acetylcholinesterase`, `acetylthiocholine`: title and principle of
  the assay;
- `Ellman`, `ellman`: reference of the method;
- `ASCh`: units shown in the formula tables (use the units of step A3);
- `TNB`, `412`, `405`: product measured, wavelength and the note on the
  wavelength.

The server (`R/server_cs.R`) does not need any other change.

### A5. Register the module

Five small changes in existing files:

1.  **`R/utils_enzymes.R`**, function `enz_settings()`: add your assay
    to the list.

    ``` r

    switch(assay_name, AChE = ACHE_ASSAY, GST = GST_ASSAY, CS = CS_ASSAY, NULL)
    ```

2.  **`R/pipelines.R`**, function `enzyme_pipeline()`: add your assay to
    the accepted names.

    ``` r
    enzyme_pipeline <- function(assay = c("AChE", "GST", "CS"), ...
    ```

3.  **`R/modules.R`**, function
    [`beatox_modules()`](https://colleenguinle.github.io/BEATOX/reference/beatox_modules.md):
    copy the block of the AChE module and paste it where the module
    should appear in the sidebar. Then edit the copy:

    ``` r
    beatox_module(
      "cs", "CS activity",
      # FALSE: the module ignores the example mode until it has example data (step A6)
      ui = function(example) tab_content(cs_tab_ui(FALSE)),
      server = function(input, output, session, context) {
        cs_module_server("cs", context$proteins, example = FALSE, log = context$log)
      },
      rcode = function(state, example, states) rcode_enzyme(state, example, !is.null(states$proteins)),
      description = "Citrate synthase activity (microplate kinetics)."
    ),
    ```

4.  **`DESCRIPTION`**, field `Collate`: add `'fct_cs.R'` after
    `'fct_ache.R'`, `'ui_cs.R'` after `'ui_ache.R'` and `'server_cs.R'`
    after `'server_ache.R'`. R loads the files in this order.

5.  **`R/references.R`**: add the reference of the method to the
    `REFERENCES` table. The table has four columns (`key`, `text`,
    `doi`, `url`): add one value to each of them, at the same position.
    The key must be the `ref_key` of step A3. The reference then appears
    in the Bibliography page and can be cited in the help texts with
    `ref_link("Srere, 1969", "srere")`.

Run `devtools::load_all()` and
[`run_app()`](https://colleenguinle.github.io/BEATOX/reference/run_app.md):
the module appears in the sidebar. Test it with one of your own plates.

### A6. Example data and tests (recommended)

To include your module in the package for other users, add:

1.  **Example data**: one or more simulated plate reader exports in
    `inst/extdata` (e.g., `CS_kinetics_plate1.xlsx`), the plate layouts
    in a new sheet of `inst/extdata/Plate_layouts_example.xlsx` and an
    entry `CS = list(...)` in `EXAMPLE_SETTINGS` (`R/example_mode.R`),
    copied from the `AChE` entry. Then, in `R/modules.R`, replace the
    two `FALSE` of step A5 with `example` and `context$example`.
    Ideally, keep the script that simulated the data in `data-raw/`
    (this folder is not part of the built package).
2.  **A test** in `tests/testthat/`, for example `test-cs.R`, that runs
    `beatox_cs()` on the example data and checks that the simulated
    activities are recovered. The AChE test in `test-enzymes.R` can
    serve as a model.
3.  **Statistics** (optional): in `R/fct_stats.R`, add `cs = "CS"` to
    `STATS_BIOMARKER_LABELS`, so that a column named `cs` in a data
    table is displayed as “CS”.

Finally, run `devtools::document()`, `devtools::test()` and
`devtools::check()`.

## Route B: other types of assay

### What a module is

A module is created with
[`beatox_module()`](https://colleenguinle.github.io/BEATOX/reference/beatox_module.md):

| Argument | Content |
|----|----|
| `id` | Unique identifier (letters, digits, `_`), e.g., `"cs"`. |
| `label` | Label shown in the sidebar, e.g., `"Citrate synthase activity"`. |
| `ui` | `function(example)` returning the content of the tab. |
| `server` | `function(input, output, session, context)`: server logic. |
| `rcode` | Optional `function(state, example, states)` returning the R code of the module. |
| `icon` | Font Awesome icon shown in the sidebar (default `"vial"`). |
| `description` | Optional one-line description, printed with the module. |

The `context` given to the server is shared by all the modules:

- `context$example`: `TRUE` when the application runs with the example
  data;
- `context$proteins()`: protein concentrations calculated in the
  Proteins module (`NULL` until they are calculated), to normalize an
  activity;
- `context$log`: analysis log used by the R code page;
- `context$results`: values returned by the servers of the previous
  modules (e.g., `context$results$stats` for the results of the
  Statistical models module).

### A first module

The identifiers of the user interface are created with
[`shiny::NS()`](https://rdrr.io/pkg/shiny/man/NS.html), and the server
is written as a Shiny module
([`shiny::moduleServer()`](https://rdrr.io/pkg/shiny/man/moduleServer.html))
with the same identifier, so that they cannot clash with those of the
other modules.

``` r

hello <- beatox_module(
  id = "hello",
  label = "Hello",
  ui = function(example) {
    ns <- shiny::NS("hello")
    shiny::tagList(
      shiny::h1("Hello"),
      shiny::numericInput(ns("n"), "A number", 2),
      shiny::textOutput(ns("text"))
    )
  },
  server = function(input, output, session, context) {
    shiny::moduleServer("hello", function(input, output, session) {
      output$text <- shiny::renderText(paste("Twice the number:", 2 * input$n))
    })
  }
)
hello
#> <BEATOX module> hello: Hello

mods <- add_beatox_module(beatox_modules(), hello, after = "looh")
names(mods)
#>  [1] "proteins"     "catalase"     "sod"          "gst"          "ache"        
#>  [6] "looh"         "hello"        "univariate"   "stats"        "multivariate"
```

``` r

run_app(modules = mods)
```

This route does not change the package: the module exists only in your R
session. `run_app(modules = ...)` can also remove or reorder modules,
e.g., `run_app(modules = beatox_modules()[c("proteins", "catalase")])`.

### A complete assay module

To add a module to the package, follow the structure of the existing
modules. Start from the module that is closest to your assay:

| Your assay | Start from |
|----|----|
| Calibration curve in microplates (end-point reading) | Proteins (`R/*_proteins.R`) or LOOH (`R/*_looh.R`) |
| Kinetics in microplates with a calibration curve | SOD (`R/*_sod.R`) |
| Kinetics in spectrophotometer cuvettes | CAT (`R/*_catalase.R`) |

Each module is made of three files and follows these steps:

1.  **Calculation functions** (`R/fct_<assay>.R`): import of the plate
    reader or spectrophotometer exports, regression, blank correction,
    results. They do not use Shiny, so that they can be tested and
    called from a script.
2.  **User interface** (`R/ui_<assay>.R`): one tab per step, named
    `01. ...`, `02. ...` (plate layout or data import, calculation,
    specific activity, export). Write the formulas with `calc_step()`
    and the parameters with `param_table()`, as in the other modules.
3.  **Server** (`R/server_<assay>.R`): a Shiny module
    ([`shiny::moduleServer()`](https://rdrr.io/pkg/shiny/man/moduleServer.html))
    whose identifiers are created with `shiny::NS("<id>")`.
4.  **Specific activity**: use `protein_source_ui()` and
    `protein_source_server(input, output, "", context$proteins)`; the
    user then chooses between a protein file and the Proteins module of
    the session.
5.  **Kinetic assays**: use the common regression framework of the
    package (`R/utils_kinetics.R`): a fixed regression window per assay
    (by default, the kinetic reading period of the laboratory protocol)
    with `kinetic_window_fit()`, the optional automatic selection of the
    most linear part of the window, the R² alert `kinetic_r2_ok()` (not
    applied to the Blank), the block of parameters
    `regression_parameters_ui()` and the “Data visualization” block
    `kinetic_view_ui()` / `kinetic_view_server()`.
6.  **Export**: an Excel workbook with every intermediate table and an
    “Analysis Parameters” sheet.
7.  **Reproducibility** (optional but recommended): a pipeline function
    (`beatox_<assay>()` in `R/pipelines.R`) that runs the whole
    calculation; a `context$log$register(id, function() list(...))` call
    in the server that returns the parameters of the current results (or
    `NULL` until the module has been run); and an `rcode` function that
    writes the call of the pipeline function with these parameters.
    Write the section titles as `"# {N}. Title ----"`: they are numbered
    automatically and appear in the RStudio document outline.
8.  **Registration**: steps 3 to 5 of A5 (`R/modules.R`, `Collate` field
    of `DESCRIPTION`, `R/references.R`).
9.  **Example data and tests**: as in A6.

A skeleton of an assay module (the calculations are left out):

``` r

xyz_module <- beatox_module(
  id = "xyz",
  label = "XYZ activity",
  ui = function(example) {
    ns <- shiny::NS("xyz")
    shiny::tagList(
      shiny::h1("XYZ activity"),
      bs4Dash::tabsetPanel(
        shiny::tabPanel("01. Data Import", shiny::fileInput(ns("file"), "Plate reader export")),
        shiny::tabPanel("02. Enzyme Activity", shiny::actionButton(ns("calculate"), "Calculate")),
        shiny::tabPanel("03. Specific Activity", protein_source_ui(ns(""))),
        shiny::tabPanel("04. Export", shiny::downloadButton(ns("download"), "Download"))
      )
    )
  },
  server = function(input, output, session, context) {
    shiny::moduleServer("xyz", function(input, output, session) {
      proteins <- protein_source_server(input, output, "", context$proteins)
      results <- shiny::reactiveVal(NULL)
      # ... calculations, stored with results(...) ...
      context$log$register("xyz", function() {
        if (is.null(results())) return(NULL)
        list(file = input$file$name)
      })
      results
    })
  },
  rcode = function(state, example, states) {
    paste0("\n\n# {N}. XYZ activity ----\n",
           "xyz <- beatox_xyz(\"", state$file, "\")\n")
  }
)
```

`protein_source_ui()` and `protein_source_server()` are internal
functions: inside the package they are available directly; from a
script, use `BEATOX:::protein_source_ui()`.

### Bioassays

Many bioassays used in ecotoxicology are read with a microplate reader,
for example:

- growth inhibition of marine microalgae (ISO 10253:2024), read by
  absorbance or by chlorophyll fluorescence;
- inhibition of the bioluminescence of *Aliivibrio fischeri* (ISO
  11348-3:2007), read by luminescence.

They can be added with Route B, because BEATOX reads the plate reader
exports whatever the signal (absorbance, fluorescence or luminescence):
the import functions only look for one column per well (and a time
column for kinetics) or a 96-well plate matrix. You can reuse:

- the plate layouts (each concentration or dilution is a sample name,
  e.g., `C1`, `C2`, with the technical replicates in several wells);
- the import of end-point readings (start from the Proteins module) or
  of kinetic readings (start from the AChE module);
- the blank correction, the removal of wells, the Excel export and the R
  code page.

You need to write:

- the calculation of the effect of each well relative to the negative
  control (e.g., % inhibition);
- the fit of the concentration-response curve and the effective
  concentrations (EC10, EC50), for example with the drc package. A new
  package must be added to the `Imports` field of `DESCRIPTION`.

Two points to check:

- **Results per individual.** The statistical modules of BEATOX expect
  one value per individual (or per replicate). An EC50 per sample cannot
  be analyzed by these modules, but the effect measured at each
  concentration on independent replicates can.
- **Signal names.** The column of the raw values is named `Absorbance`
  in the shared functions, and the graphs show “Abs”. In a fluorescence
  or luminescence module, change the labels shown to the user (e.g.,
  relative fluorescence units, RFU, or relative light units, RLU). When
  a plate reader export contains several measurements, the import uses
  the sheet whose name contains “absorbance” first: check that the right
  measurement is read.

## Common problems

- **The module works after `devtools::load_all()` but not once the
  package is installed, or `devtools::check()` reports
  `could not find function "cs_tab_ui"`**: the new files are missing
  from the `Collate` field of `DESCRIPTION` (step A5.4).
- **`'arg' should be one of "AChE", "GST"`**: the assay was not added to
  `enzyme_pipeline()` (step A5.2).
- **The units shown are `nmol/min/mL` instead of those of your assay**:
  the assay was not added to `enz_settings()` (step A5.1).
- **A change is not visible in the application**: run
  `devtools::load_all()` again, then
  [`run_app()`](https://colleenguinle.github.io/BEATOX/reference/run_app.md).
- **`devtools::check()` warns about non-ASCII characters**: in R code,
  write special characters with their Unicode code, e.g., `"µL"` for µL
  and `"ε"` for ε (comments can contain any character).
- **The module does not appear in the sidebar**: it was not added to
  [`beatox_modules()`](https://colleenguinle.github.io/BEATOX/reference/beatox_modules.md)
  in `R/modules.R`.

## Contributing a module

Modules that may be useful to other laboratories are welcome in the
package. Commit your changes in GitHub Desktop, push them to your fork,
then open a pull request on the BEATOX repository (see
`CONTRIBUTING.md`). Include the protocol of the assay (formulas and
default parameters), an example dataset and tests. You can also open an
issue first to discuss the module.
