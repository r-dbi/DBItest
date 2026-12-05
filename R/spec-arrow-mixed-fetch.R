#' spec_arrow_mixed_fetch
#' @family Arrow specifications
#' @usage NULL
#' @format NULL
#' @keywords NULL
spec_arrow_mixed_fetch <- list(
  arrow_mixed_fetch_query_refused = function(ctx, con) {
    skip_if_not_dbitest(ctx, "1.9.0.2")
    if (isTRUE(ctx$tweaks$allow_mixed_fetch)) {
      skip("tweak: allow_mixed_fetch")
    }

    #' @section Specification:
    #' Fetching the rows of one result both as data frames and as Arrow objects is optional.
    #' This covers calling [dbFetchArrowChunk()] or [dbFetchArrow()] on a result created with [dbSendQuery()],
    #' and calling [dbFetch()] with an `n` other than -1 on a result created with [dbSendQueryArrow()].
    #' A backend that does not support it raises an error on such an attempt.
    query <- trivial_query(25, .ctx = ctx, .order_by = "a")
    result <- trivial_df(25)

    res <- dbSendQuery(con, query)
    on.exit(if (!is.null(res)) dbClearResult(res))
    rows_1 <- check_df(dbFetch(res, n = 3))
    expect_error(dbFetchArrowChunk(res))
    expect_error(dbFetchArrow(res))

    #' The result remains valid,
    #' fetching continues with the next row that has not been fetched yet,
    expect_true(dbIsValid(res))
    rows_2 <- check_df(dbFetch(res))
    expect_equal(unrowname(rbind(rows_1, rows_2)), result)
    expect_true(dbHasCompleted(res))

    #' and the result can be cleared with [dbClearResult()].
    expect_invisible_true(dbClearResult(res))
    res <- NULL
  },

  arrow_mixed_fetch_arrow_query_refused = function(ctx, con) {
    skip_if_not_dbitest(ctx, "1.9.0.2")
    if (isTRUE(ctx$tweaks$allow_mixed_fetch)) {
      skip("tweak: allow_mixed_fetch")
    }

    query <- trivial_query(25, .ctx = ctx, .order_by = "a")
    result <- trivial_df(25)

    res <- dbSendQueryArrow(con, query)
    on.exit(if (!is.null(res)) dbClearResult(res))
    chunks <- list(check_arrow(dbFetchArrowChunk(res)))
    expect_error(dbFetch(res, n = 3))

    expect_true(dbIsValid(res))
    while (!dbHasCompleted(res)) {
      chunks <- c(chunks, list(check_arrow(dbFetchArrowChunk(res))))
    }
    expect_equal(unrowname(do.call(rbind, chunks)), result)

    expect_invisible_true(dbClearResult(res))
    res <- NULL
  },

  arrow_mixed_fetch_query = function(ctx, con) {
    skip_if_not_dbitest(ctx, "1.9.0.2")
    if (!isTRUE(ctx$tweaks$allow_mixed_fetch)) {
      skip("tweak: !allow_mixed_fetch")
    }

    #' A backend that supports it returns every row exactly once and in order,
    #' whichever kind of fetch is used.
    #' The data frames converted from the Arrow objects have the same column types
    #' as the data frames returned by [dbFetch()].
    #' [dbGetRowCount()] and [dbHasCompleted()] account for the rows fetched by both kinds,
    #' and the result can be cleared with [dbClearResult()].
    query <- trivial_query(25, .ctx = ctx, .order_by = "a")
    result <- trivial_df(25)

    res <- dbSendQuery(con, query)
    on.exit(if (!is.null(res)) dbClearResult(res))
    pieces <- list(check_df(dbFetch(res, n = 3)))
    expect_equal(dbGetRowCount(res), 3)
    expect_false(dbHasCompleted(res))

    pieces <- c(pieces, list(check_arrow(dbFetchArrowChunk(res))))
    expect_equal(dbGetRowCount(res), sum(map_int(pieces, nrow)))

    pieces <- c(pieces, list(check_df(dbFetch(res, n = 3))))
    expect_equal(dbGetRowCount(res), sum(map_int(pieces, nrow)))

    pieces <- c(pieces, list(check_arrow(dbFetchArrow(res))))
    expect_equal(dbGetRowCount(res), 25)
    expect_true(dbHasCompleted(res))

    expect_mixed_fetch_pieces(pieces, result)
    expect_invisible_true(dbClearResult(res))
    res <- NULL
  },

  arrow_mixed_fetch_arrow_query = function(ctx, con) {
    skip_if_not_dbitest(ctx, "1.9.0.2")
    if (!isTRUE(ctx$tweaks$allow_mixed_fetch)) {
      skip("tweak: !allow_mixed_fetch")
    }

    query <- trivial_query(25, .ctx = ctx, .order_by = "a")
    result <- trivial_df(25)

    res <- dbSendQueryArrow(con, query)
    on.exit(if (!is.null(res)) dbClearResult(res))
    pieces <- list(check_arrow(dbFetchArrowChunk(res)))
    expect_equal(dbGetRowCount(res), sum(map_int(pieces, nrow)))

    pieces <- c(pieces, list(check_df(dbFetch(res, n = 3))))
    expect_equal(dbGetRowCount(res), sum(map_int(pieces, nrow)))

    pieces <- c(pieces, list(check_arrow(dbFetchArrowChunk(res))))
    expect_equal(dbGetRowCount(res), sum(map_int(pieces, nrow)))

    pieces <- c(pieces, list(check_df(dbFetch(res))))
    expect_equal(dbGetRowCount(res), 25)
    expect_true(dbHasCompleted(res))

    expect_mixed_fetch_pieces(pieces, result)
    expect_invisible_true(dbClearResult(res))
    res <- NULL
  },

  #
  NULL
)

# Checks the data frames fetched from one result with a mix of dbFetch() and Arrow fetches.
# Each piece must have the column types of the expected data frame,
# because rbind() would silently coerce an integer column to a double one.
# Together, the pieces must return every row of the expected data frame exactly once and in order.
expect_mixed_fetch_pieces <- function(pieces, result) {
  for (piece in pieces) {
    expect_identical(map(piece, class), map(result, class))
  }
  expect_equal(unrowname(do.call(rbind, pieces)), result)
}
