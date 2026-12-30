test_that("test_setup is called for the group and once for each test that runs", {
  skip_if_not_installed("RSQLite")
  log <- local_logged_context()

  problems <- inner_problems(test_sql(
    skip = "write_table_row_names_false",
    run_only = c(
      "write_table_row_names_default",
      "write_table_row_names_false",
      "write_table_row_names_true_exists"
    ),
    ctx = log$ctx
  ))

  expect_identical(problems, character())
  expect_identical(
    grep("^(setup|cleanup):", log$events, value = TRUE),
    c(
      "setup:group-sql",
      "setup:write_table_row_names_true_exists",
      "cleanup:write_table_row_names_true_exists",
      "setup:write_table_row_names_default",
      "cleanup:write_table_row_names_default",
      "cleanup:group-sql"
    )
  )
})

test_that("test_setup comes before the connections, its cleanup after their end and the removal of tables", {
  skip_if_not_installed("RSQLite")
  log <- local_logged_context()

  # This test has a connection of its own and a table that run_tests() removes
  test_result(
    skip = character(),
    run_only = "send_statement_only_one_result_set",
    ctx = log$ctx
  )
  events <- log$events

  expect_identical(
    events[1:3],
    c(
      "setup:group-result",
      "connect",
      "setup:send_statement_only_one_result_set"
    )
  )
  end <- match("cleanup:send_statement_only_one_result_set", events)
  expect_gt(end, max(which(events == "remove")))
  expect_identical(events[-seq_len(end)], "cleanup:group-result")
})

test_that("test_setup cleans up after a test that fails", {
  skip_if_not_installed("RSQLite")
  log <- local_logged_context()
  local_mocked_bindings(dbWriteTable = function(...) {
    stop("broken", call. = FALSE)
  })

  problems <- inner_problems(
    test_sql(
      skip = character(),
      run_only = "write_table_row_names_default",
      ctx = log$ctx
    )
  )

  expect_match(problems, "broken")
  expect_identical(
    log$events[-(1:3)],
    c("remove", "cleanup:write_table_row_names_default", "cleanup:group-sql")
  )
})

test_that("an error in test_setup fails the test and names the tweak", {
  skip_if_not_installed("RSQLite")
  log <- local_logged_context(function(name, frame) {
    if (name == "write_table_row_names_default") {
      stop("no recording", call. = FALSE)
    }
  })

  problems <- inner_problems(
    test_sql(
      skip = character(),
      run_only = "write_table_row_names_default",
      ctx = log$ctx
    )
  )

  expect_length(problems, 1L)
  expect_match(
    problems,
    "`test_setup` tweak failed for \"write_table_row_names_default\""
  )
  expect_match(problems, "no recording")
})

test_that("an error in test_setup for a group stops the run before the connection", {
  skip_if_not_installed("RSQLite")
  log <- local_logged_context(function(name, frame) {
    stop("no recording", call. = FALSE)
  })

  expect_error(
    test_sql(
      skip = character(),
      run_only = "write_table_row_names_default",
      ctx = log$ctx
    ),
    "`test_setup` tweak failed for \"group-sql\""
  )
  expect_identical(log$events, character())
})

test_that("an unusable test_setup is refused", {
  skip_if_not_installed("RSQLite")

  for (value in list(1, "setup", TRUE, list(), character())) {
    log <- local_logged_context(value)
    expect_error(
      test_sql(
        skip = character(),
        run_only = "write_table_row_names_default",
        ctx = log$ctx
      ),
      "`test_setup` must be a function or `NULL`"
    )
    expect_identical(log$events, character())
  }
})

test_that("the names of all tests and groups can be told apart and used as file names", {
  skip_if_not_installed("RSQLite")

  called <- new.env(parent = emptyenv())
  ctx <- make_context(
    RSQLite::SQLite(),
    list(dbname = ":memory:"),
    set_as_default = FALSE,
    tweaks = tweaks(test_setup = function(name, frame) {
      called$names <- c(called$names, name)
    })
  )
  # With all tests skipped, only the groups are set up
  inner_problems(test_all(skip = ".*", ctx = ctx))
  groups <- called$names
  expect_gt(length(groups), 0L)
  # test_stress() is not part of test_all(),
  # and it fails in run_tests() at the check of `test_suite`, before the hook:
  # https://github.com/r-dbi/DBItest/issues/593
  groups <- c(groups, group_setup_name("Stress"))
  tests <- names(spec_all)[names(spec_all) != ""]
  names_all <- c(groups, tests)

  expect_match(groups, "^group-")
  expect_match(tests, "^[a-z0-9_]+$")
  expect_match(names_all, "^[a-z0-9_-]+$")
  expect_identical(anyDuplicated(tolower(names_all)), 0L)
  expect_lte(max(nchar(names_all)), 64L)
  expect_false(any(grepl("^(con|prn|aux|nul|com[0-9]|lpt[0-9])$", names_all)))
})
