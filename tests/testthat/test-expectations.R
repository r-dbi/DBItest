test_that("expect_all_args_have_default_values() accepts any default value", {
  expect_success(expect_all_args_have_default_values(function() NULL))
  expect_success(expect_all_args_have_default_values(function(...) NULL))
  expect_success(expect_all_args_have_default_values(
    function(x = "", y = NULL, z = character(), w = c("a", "b"), ...) NULL
  ))
  expect_success(expect_all_args_have_default_values(
    function(x = NA, y = x, z = f()) NULL
  ))
})

test_that("expect_all_args_have_default_values() rejects missing defaults", {
  expect_failure(
    expect_all_args_have_default_values(function(x) NULL),
    "has arguments without default values"
  )
  # nolint next: function_argument_linter. The missing default is the point.
  expect_failure(expect_all_args_have_default_values(function(x = "", y) NULL))
  expect_failure(expect_all_args_have_default_values(function(x, ...) NULL))
  expect_failure(expect_all_args_have_default_values(function(..., x) NULL))
})

test_that("expect_mixed_fetch_pieces() accepts all rows in order with the same column types", {
  result <- data.frame(a = 1:5 + 0.5, b = letters[1:5])
  pieces <- list(result[1:2, ], result[3, ], result[4:5, ])
  expect_success(expect_mixed_fetch_pieces(pieces, result, pieces[[1]]))
})

test_that("expect_mixed_fetch_pieces() rejects a lost row", {
  result <- data.frame(a = 1:5 + 0.5, b = letters[1:5])
  pieces <- list(result[1:2, ], result[4:5, ])
  expect_failure(expect_mixed_fetch_pieces(pieces, result, pieces[[1]]))
})

test_that("expect_mixed_fetch_pieces() rejects a piece with other column types", {
  result <- data.frame(a = 1:5, b = letters[1:5])
  pieces <- list(result[1:2, ], data.frame(a = c(3, 4, 5), b = letters[3:5]))
  expect_failure(expect_mixed_fetch_pieces(pieces, result, pieces[[1]]))
})
