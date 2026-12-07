test_that("Exported DBI methods as expected", {
  skip_if_not_installed("DBI", "1.1.3.9002")

  expect_equal(missing_dbi_generics(), character())
})

test_that("DBI generics unknown to DBItest are ignored", {
  known <- all_dbi_generics()

  expect_equal(missing_dbi_generics(known, c(known, "dbUnknownGeneric")), character())
})

test_that("dbClearArrowChunk() is optional for older DBI versions", {
  known <- all_dbi_generics()

  expect_equal(missing_dbi_generics(known, setdiff(known, "dbClearArrowChunk")), character())
})

test_that("DBI generics missing from DBI are reported", {
  known <- all_dbi_generics()

  expect_equal(missing_dbi_generics(known, setdiff(known, "dbFetch")), "dbFetch")
})
