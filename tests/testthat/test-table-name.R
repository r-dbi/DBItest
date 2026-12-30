# The example from the documentation of the `table_name` tweak
named_after_test <- function(name, index = NULL) paste(c("dbit", name, index), collapse = "_")

# Runs tests against SQLite, returns the names of the tables that they have written
written_tables <- function(run_only, table_name) {
  ctx <- make_context(
    RSQLite::SQLite(),
    list(dbname = ":memory:"),
    set_as_default = FALSE,
    tweaks = tweaks(table_name = table_name)
  )

  state <- new.env()
  local_mocked_bindings(dbWriteTable = function(conn, name, value, ...) {
    state$written <- c(state$written, name)
    DBI::dbWriteTable(conn, name, value, ...)
  })

  test_sql(skip = character(), run_only = run_only, ctx = ctx)
  state$written
}

test_that("table names are random by default", {
  expect_null(tweaks()$table_name)

  local_table_names("roundtrip_date", NULL)
  withr::local_seed(1)
  first <- new_table_name()
  second <- new_table_name()

  withr::local_seed(1)
  expect_identical(c(first, second), c(random_table_name(), random_table_name()))
  expect_match(first, "^dbit[a-z]{10}$")
  expect_false(first == second)
})

test_that("the function gets the test name, and an index from the second name on", {
  state <- new.env()
  local_table_names("roundtrip_date", function(...) {
    state$calls <- c(state$calls, list(list(...)))
    paste0("table_", length(state$calls))
  })

  expect_identical(
    c(new_table_name(), new_table_name(), new_table_name()),
    c("table_1", "table_2", "table_3")
  )
  expect_identical(
    state$calls,
    list(list("roundtrip_date"), list("roundtrip_date", 2L), list("roundtrip_date", 3L))
  )
})

test_that("run_tests() passes the test name and the tweak to the table names", {
  skip_if_not_installed("RSQLite")

  # The first test asks for two names itself,
  # the second gets its name as an argument from run_tests()
  run_only <- c("write_table_row_names_false", "write_table_row_names_default")

  expect_identical(
    written_tables(run_only, named_after_test),
    c(
      "dbit_write_table_row_names_false",
      "dbit_write_table_row_names_false_2",
      "dbit_write_table_row_names_default"
    )
  )
})

test_that("table names do not depend on which other tests run", {
  skip_if_not_installed("RSQLite")

  expect_identical(
    written_tables("write_table_row_names_default", named_after_test),
    "dbit_write_table_row_names_default"
  )
})

test_that("an unusable table name fails with a clear message", {
  unusable <- list(NULL, 1, NA_character_, "", character(), c("a", "b"))
  for (value in unusable) {
    local_table_names("roundtrip_date", function(name, index = NULL) value)
    expect_error(new_table_name(), "`table_name\\(\\)` must be a single string")
  }

  local_table_names("roundtrip_date", "dbit")
  expect_error(new_table_name(), "`table_name` must be a function")

  # Not ignored, although it is empty
  local_table_names("roundtrip_date", tweaks(table_name = list())$table_name)
  expect_error(new_table_name(), "`table_name` must be a function")
})

test_that("only new_table_name() asks for random names", {
  # Specs and the parts of the bind tests are functions in lists
  asks <- function(x) {
    if (is.function(x)) {
      "random_table_name" %in% all.names(body(x))
    } else {
      is.list(x) && any(vapply(x, asks, logical(1)))
    }
  }
  expect_named(Filter(asks, as.list(asNamespace("DBItest"))), "new_table_name")
})

test_that("the previous state is restored after a nested or failing run", {
  local_table_names("outer_test", named_after_test)
  expect_identical(new_table_name(), "dbit_outer_test")

  local({
    local_table_names("inner_test", named_after_test)
    expect_identical(new_table_name(), "dbit_inner_test")
  })
  expect_identical(new_table_name(), "dbit_outer_test_2")

  expect_error(
    local({
      local_table_names("failing_test", function(name, index = NULL) stop("out of names", call. = FALSE))
      new_table_name()
    }),
    "out of names"
  )
  expect_identical(new_table_name(), "dbit_outer_test_3")
})
