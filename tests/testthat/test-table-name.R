test_that("table names are random by default", {
  expect_false(tweaks()$stable_table_names)

  local_table_names("roundtrip_date", stable = FALSE)
  withr::local_seed(1)
  first <- new_table_name()
  withr::local_seed(2)

  expect_match(first, "^dbit[a-z]{10}$")
  expect_false(new_table_name() == first)
})

test_that("stable table names depend only on the test name and the number of earlier requests", {
  local_table_names("first_test", stable = TRUE)
  first <- c(new_table_name(), new_table_name())

  local_table_names("second_test", stable = TRUE)
  second <- new_table_name()

  local_table_names("first_test", stable = TRUE)
  expect_identical(c(new_table_name(), new_table_name()), first)
  expect_false(second %in% first)
})

test_that("stable table names are the same on every platform and R version", {
  local_table_names("roundtrip_date", stable = TRUE)

  # Recorded traffic contains these names, a change here invalidates it
  expect_identical(
    c(new_table_name(), new_table_name()),
    c("dbitloczjlyjfz", "dbitcwzdmcghkb")
  )
})

test_that("stable table names are distinct over all spec tests", {
  test_names <- names(spec_all)[names(spec_all) != ""]
  expect_identical(anyDuplicated(test_names), 0L)

  table_names <- unlist(lapply(test_names, function(test_name) {
    local_table_names(test_name, stable = TRUE)
    vapply(1:100, function(i) new_table_name(), character(1))
  }))

  expect_match(table_names, "^dbit[a-z]{10}$")
  expect_identical(anyDuplicated(table_names), 0L)
})

test_that("the previous test name and count are restored", {
  local_table_names("outer_test", stable = TRUE)
  first <- new_table_name()
  second <- new_table_name()

  local_table_names("outer_test", stable = TRUE)
  expect_identical(new_table_name(), first)
  local({
    local_table_names("inner_test", stable = TRUE)
    new_table_name()
  })
  expect_identical(new_table_name(), second)
})

test_that("stable table names leave the random number generator alone", {
  local_table_names("roundtrip_date", stable = TRUE)
  withr::local_seed(1)
  seed <- get(".Random.seed", envir = globalenv())

  new_table_name()

  expect_identical(get(".Random.seed", envir = globalenv()), seed)
})

test_that("run_tests() passes the test name and the tweak to the table names", {
  skip_if_not_installed("RSQLite")

  ctx <- make_context(
    RSQLite::SQLite(),
    list(dbname = ":memory:"),
    set_as_default = FALSE,
    tweaks = tweaks(stable_table_names = TRUE)
  )

  state <- new.env()
  local_mocked_bindings(dbWriteTable = function(conn, name, value, ...) {
    state$sent <- c(state$sent, name)
    DBI::dbWriteTable(conn, name, value, ...)
  })

  # The names that each of the two tests gets when stable names are in effect
  stable_names <- function(test_name, n) {
    local_table_names(test_name, stable = TRUE)
    vapply(seq_len(n), function(i) new_table_name(), character(1))
  }
  expected <- c(
    # Asks for two names itself
    stable_names("write_table_row_names_false", 2L),
    # Gets its name as an argument from run_tests()
    stable_names("write_table_row_names_default", 1L)
  )

  test_sql(
    skip = character(),
    run_only = c(
      "write_table_row_names_false",
      "write_table_row_names_default"
    ),
    ctx = ctx
  )

  expect_identical(state$sent, expected)
})
