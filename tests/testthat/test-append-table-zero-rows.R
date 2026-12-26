skip_if_not_installed("RSQLite")

test_that("append_table_zero_rows specs pass on RSQLite", {
  db_file <- withr::local_tempfile(fileext = ".sqlite")
  ctx <- make_context(
    RSQLite::SQLite(),
    list(dbname = db_file),
    tweaks = tweaks(
      dbitest_version = "1.9.1.1",
      constructor_relax_args = TRUE,
      logical_return = function(x) as.integer(x)
    ),
    set_as_default = FALSE,
    name = "RSQLite-zero-rows"
  )

  ok <- test_sql(run_only = "^append_table_zero_rows.*", ctx = ctx)
  expect_length(ok, 4L)
  expect_true(all(ok))
})
