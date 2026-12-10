# Contributing to BEATOX

Thank you for your interest in BEATOX. Contributions of all kinds are
welcome: bug reports, questions, suggestions, documentation, new assay
modules and code.

## Reporting a problem or asking a question

Open an [issue](https://github.com/colleenguinle/BEATOX/issues) and
choose the template that fits (“Bug report”, “Feature request” or
“Question”). For a bug, please give:

- the version of BEATOX (`packageVersion("BEATOX")`) and of R
  (`R.version.string`), and your operating system;
- the module and the tab where the problem occurs, and the steps that
  lead to it;
- the error message, if any, and, when possible, a small data file that
  reproduces the problem (remove or anonymize any confidential data).

## Proposing a change

1.  Fork the repository and create a branch from `main`.
2.  Make your change. Follow the style of the existing code (two-space
    indentation, `snake_case` names, explicit `package::function()`
    calls).
3.  Add or update the tests in `tests/testthat/` and run them with
    `devtools::test()`; run `devtools::check()` before opening the pull
    request.
4.  Document new exported functions with roxygen2 comments and update
    `NEWS.md`.
5.  Open a pull request that describes the change and the reason for it.

## Adding an assay module

New biomarkers or biochemical endpoints can be added as independent
modules. The conventions (steps, shared protein concentrations, Excel
export, R code, example data and tests) are described in
[`vignette("adding-a-module", package = "BEATOX")`](https://colleenguinle.github.io/BEATOX/articles/adding-a-module.md).
