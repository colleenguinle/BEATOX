# The application is built from the list of modules: a new module can be
# added without changing the code of the other modules.

test_that("the modules of the package are listed in the order of the sidebar", {
  mods <- beatox_modules()
  expect_equal(names(mods), c("proteins", "catalase", "sod", "gst", "ache", "looh", "univariate", "stats", "multivariate"))
  expect_true(all(vapply(mods, inherits, logical(1), what = "beatox_module")))
  menu <- menu_table(mods)
  expect_equal(menu$tab[1], "home")
  expect_equal(utils::tail(menu$tab, 2), c("rcode", "bibliography"))
})

test_that("a new module is added to the sidebar, the servers and the R script", {
  hello <- beatox_module(
    id = "hello", label = "Hello module",
    ui = function(example) shiny::tagList(shiny::h1("Hello"), shiny::textOutput("hello_text")),
    server = function(input, output, session, context) {
      output$hello_text <- shiny::renderText("hi")
      context$log$register("hello", function() list(n = 1))
      "returned value"
    },
    rcode = function(state, example, states) paste0("\n\n# {N}. Hello module ----\nn <- ", state$n, "\n")
  )
  mods <- add_beatox_module(beatox_modules(), hello, after = "looh")
  expect_equal(match("hello", names(mods)), match("looh", names(mods)) + 1)
  html <- as.character(app_ui(NULL, modules = mods))
  expect_match(html, "Hello module", fixed = TRUE)
  expect_match(html, "hello_text", fixed = TRUE)

  shiny::testServer(function(input, output, session) {
    app_server(input, output, session, modules = mods)
  }, {
    session$flushReact()
    expect_equal(output$hello_text, "hi")
  })

  script <- rcode_generate(list(hello = list(n = 1)), modules = mods)
  expect_match(script, "# 2. Hello module ----", fixed = TRUE)
  expect_match(script, "Modules included: Hello module", fixed = TRUE)
})

test_that("modules are checked", {
  expect_error(beatox_module("bad id", "x", ui = function(example) NULL), "letters")
  expect_error(beatox_module("home", "x", ui = function(example) NULL), "reserved")
  m <- beatox_module("x", "X", ui = function(example) NULL)
  expect_error(add_beatox_module(beatox_modules(), m, after = "nope"), "Unknown module")
  expect_error(check_modules(c(beatox_modules(), list(proteins = beatox_modules()$proteins))), "Duplicated")
  # an application without some modules
  small <- beatox_modules()[c("proteins", "gst")]
  html <- as.character(app_ui(NULL, modules = small))
  expect_false(grepl("cat-import_type", html, fixed = TRUE))
  expect_match(html, "gst-run_regression", fixed = TRUE)
})
