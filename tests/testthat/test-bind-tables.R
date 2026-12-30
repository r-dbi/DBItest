test_that("bind tests respect the temporary_tables tweak and clean up", {
  skip_if_not_installed("RSQLite")

  # The tables that a bind test writes, and those that it leaves behind
  bind_tables <- function(temporary_tables) {
    path <- withr::local_tempfile()
    ctx <- make_context(
      RSQLite::SQLite(),
      list(dbname = path),
      set_as_default = FALSE,
      tweaks = tweaks(placeholder_pattern = "?", temporary_tables = temporary_tables)
    )

    state <- new.env()
    local_mocked_bindings(dbWriteTable = function(conn, name, value, ..., temporary = FALSE) {
      state$temporary <- c(state$temporary, temporary)
      DBI::dbWriteTable(conn, name, value, ..., temporary = temporary)
    })
    test_meta(run_only = c("bind_return_value_statement", "stream_bind_return_value_statement"), ctx = ctx)

    con <- DBI::dbConnect(RSQLite::SQLite(), path)
    withr::defer(DBI::dbDisconnect(con))
    list(temporary = unique(state$temporary), left = DBI::dbListTables(con))
  }

  expect_identical(bind_tables(TRUE), list(temporary = TRUE, left = character()))
  expect_identical(bind_tables(FALSE), list(temporary = FALSE, left = character()))
})
