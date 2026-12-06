test_that("Exported DBI methods as expected", {
  skip_if_not_installed("DBI", "1.1.3.9002")

  generics <- all_dbi_generics()
  # dbClearArrowChunk() is exported only from DBI 1.4.0 on.
  if (!("dbClearArrowChunk" %in% getNamespaceExports("DBI"))) {
    generics <- setdiff(generics, "dbClearArrowChunk")
  }

  expect_equal(generics, fetch_dbi_generics())
})
