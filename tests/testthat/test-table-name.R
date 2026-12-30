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
    c("dbitamljfpdnvc", "dbitrtiohglkaf")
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
