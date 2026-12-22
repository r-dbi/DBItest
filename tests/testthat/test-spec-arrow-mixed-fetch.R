test_that("the specs for refused mixed fetches pass with RSQLite", {
  skip_if_not_installed("RSQLite")

  ctx <- make_context(
    RSQLite::SQLite(),
    list(dbname = withr::local_tempfile(fileext = ".sqlite")),
    set_as_default = FALSE,
    tweaks = tweaks(dbitest_version = "1.9.0.2"),
    name = "RSQLite"
  )
  ok <- test_arrow(run_only = "arrow_mixed_fetch_.*_refused", ctx = ctx)
  expect_equal(ok, c(TRUE, TRUE))
})

test_that("write_mixed_fetch_table() writes more rows than a default Arrow chunk, read back in order", {
  skip_if_not_installed("RSQLite")

  con <- withr::local_db_connection(DBI::dbConnect(RSQLite::SQLite(), ":memory:"))
  data <- write_mixed_fetch_table(con, "mixed")
  expect_gt(nrow(data$result), 256)
  expect_equal(DBI::dbGetQuery(con, data$query), data$result)
})
