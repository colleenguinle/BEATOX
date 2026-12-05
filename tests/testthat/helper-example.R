# Helpers shared by the tests: example files, plate layouts, sample
# tables and true values of the (fictitious) example dataset.

ex <- function(f) beatox_example_file(f)
S <- EXAMPLE_SETTINGS

ex_layout <- function(sheet) plate_to_long(example_layout(sheet))

ex_truth <- function() {
  as.data.frame(readxl::read_excel(ex(S$layouts_file), sheet = "True values (simulation)"))
}

# Imports the example files of the samples plates of a module
ex_import_plates <- function(files, sheets, fun) {
  combine_plate_imports(lapply(seq_along(files), function(p) fun(ex(files[p]), ex_layout(sheets[p]))))
}

ex_ids <- function(sheets, ids_fun) unique(unlist(lapply(sheets, function(s) ids_fun(ex_layout(s)))))

rel_err <- function(est, true) abs(est - true) / true

true_of <- function(means, col_est, col_true, drop = character(0)) {
  t <- ex_truth()
  t <- t[!t$SampleID %in% drop, ]
  list(est = means[[col_est]][match(t$SampleID, means$SampleID)], true = t[[col_true]])
}
