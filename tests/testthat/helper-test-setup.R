# Creates a context for RSQLite that logs connections, table removals
# and the calls of the `test_setup` tweak with their cleanup.
# The mocks last until the calling frame exits.
local_logged_context <- function(test_setup = NULL, frame = parent.frame()) {
  log <- new.env(parent = emptyenv())
  log$events <- character()
  log$connections <- list()
  add <- function(...) log$events <- c(log$events, paste0(...))

  connect_orig <- connect
  local_mocked_bindings(
    connect = function(ctx, ...) {
      add("connect")
      con <- connect_orig(ctx, ...)
      log$connections <- c(log$connections, list(con))
      con
    },
    dbRemoveTable = function(conn, name, ...) {
      add("remove")
      DBI::dbRemoveTable(conn, name, ...)
    },
    .env = frame
  )

  if (is.null(test_setup)) {
    test_setup <- function(name, frame) {
      add("setup:", name)
      opened <- length(log$connections)
      withr::defer(
        {
          unit <- log$connections[seq_along(log$connections) > opened]
          add(
            "cleanup:",
            name,
            if (any(vapply(unit, DBI::dbIsValid, logical(1)))) {
              " with open connections"
            }
          )
        },
        envir = frame
      )
    }
  }

  log$ctx <- make_context(
    RSQLite::SQLite(),
    list(dbname = ":memory:"),
    set_as_default = FALSE,
    tweaks = tweaks(test_setup = test_setup)
  )
  log
}

# Runs code that contains tests, and returns the messages of their errors and failures
# instead of reporting them.
inner_problems <- function(code) {
  reporter <- testthat::ListReporter$new()
  reporter$start_file("inner")
  testthat::with_reporter(reporter, code)
  results <- unlist(
    lapply(reporter$get_results(), `[[`, "results"),
    recursive = FALSE
  )
  problems <- Filter(
    function(x) inherits(x, c("expectation_error", "expectation_failure")),
    results
  )
  vapply(problems, conditionMessage, character(1))
}
