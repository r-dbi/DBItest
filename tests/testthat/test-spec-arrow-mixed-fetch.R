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
