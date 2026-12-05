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

    #' @section Specification for mixing data frame and Arrow fetches:
    #' Fetching the rows of one result both as data frames and as Arrow objects is optional.
    #' This covers calling [dbFetchArrowChunk()] or [dbFetchArrow()] on a result created with [dbSendQuery()],
    #' and calling [dbFetch()] with an `n` other than -1 on a result created with [dbSendQueryArrow()].
    #' Calling [dbFetch()] with `n = -1` on a result created with [dbSendQueryArrow()] is not mixing:
    #' DBI defines it as the conversion of the result of [dbFetchArrow()] to a data frame.
    #' DBI defines no such conversion for [dbFetchArrow()] on a result created with [dbSendQuery()].
    #'
    #' A backend that does not support mixing raises an error on such an attempt.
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
    expect_error(dbFetch(res, n = 3))

    expect_true(dbIsValid(res))
    chunks <- list(check_arrow(dbFetchArrowChunk(res)))
    # Bounded, so that a backend that never completes fails instead of hanging the suite:
    # one row per chunk, plus one chunk to detect the end, is the most this result can need.
    for (i in seq_len(nrow(result) + 1L)) {
      if (dbHasCompleted(res)) {
        break
      }
      expect_error(dbFetch(res, n = 3))
      chunks <- c(chunks, list(check_arrow(dbFetchArrowChunk(res))))
    }
    expect_true(dbHasCompleted(res))
    expect_equal(unrowname(do.call(rbind, chunks)), result)

    expect_invisible_true(dbClearResult(res))
    res <- NULL
  },

  arrow_mixed_fetch_query = function(ctx, con, table_name) {
    skip_if_not_dbitest(ctx, "1.9.0.2")
    if (!isTRUE(ctx$tweaks$allow_mixed_fetch)) {
      skip("tweak: !allow_mixed_fetch")
    }

    #' A backend that supports mixing returns every row exactly once and in order,
    #' whichever kind of fetch is used.
    #' The data frames converted from the Arrow objects have the same column types
    #' as the data frames returned by [dbFetch()].
    #' [dbGetRowCount()] and [dbHasCompleted()] account for the rows fetched by both kinds,
    #' and the result can be cleared with [dbClearResult()].
    data <- write_mixed_fetch_table(con, table_name)

    res <- dbSendQuery(con, data$query)
    on.exit(if (!is.null(res)) dbClearResult(res))
    pieces <- list(check_df(dbFetch(res, n = 3)))
    expect_equal(dbGetRowCount(res), 3)
    expect_false(dbHasCompleted(res))

    pieces <- c(pieces, list(check_arrow(dbFetchArrowChunk(res))))
    if (dbHasCompleted(res)) {
      expect_equal(dbGetRowCount(res), nrow(data$result))
      expect_mixed_fetch_pieces(pieces, data$result, pieces[[1]])
      expect_invisible_true(dbClearResult(res))
      res <- NULL
      skip("The first Arrow chunk covers the rest of the result, no rows are left for dbFetch().")
    }
    expect_equal(dbGetRowCount(res), sum(map_int(pieces, nrow)))

    remaining <- nrow(data$result) - sum(map_int(pieces, nrow))
    pieces <- c(pieces, list(check_df(dbFetch(res, n = 3))))
    expect_equal(nrow(pieces[[3]]), min(3L, remaining))
    expect_equal(dbGetRowCount(res), sum(map_int(pieces, nrow)))

    pieces <- c(pieces, list(check_arrow(dbFetchArrow(res))))
    expect_equal(dbGetRowCount(res), nrow(data$result))
    expect_true(dbHasCompleted(res))

    expect_mixed_fetch_pieces(pieces, data$result, pieces[[1]])
    expect_invisible_true(dbClearResult(res))
    res <- NULL
  },

  arrow_mixed_fetch_arrow_query = function(ctx, con, table_name) {
    skip_if_not_dbitest(ctx, "1.9.0.2")
    if (!isTRUE(ctx$tweaks$allow_mixed_fetch)) {
      skip("tweak: !allow_mixed_fetch")
    }

    data <- write_mixed_fetch_table(con, table_name)

    res <- dbSendQueryArrow(con, data$query)
    on.exit(if (!is.null(res)) dbClearResult(res))
    pieces <- list(check_df(dbFetch(res, n = 3)))
    expect_equal(dbGetRowCount(res), 3)

    pieces <- c(pieces, list(check_arrow(dbFetchArrowChunk(res))))
    if (dbHasCompleted(res)) {
      expect_equal(dbGetRowCount(res), nrow(data$result))
      expect_mixed_fetch_pieces(pieces, data$result, pieces[[1]])
      expect_invisible_true(dbClearResult(res))
      res <- NULL
      skip("The first Arrow chunk covers the rest of the result, no rows are left for dbFetch().")
    }
    expect_equal(dbGetRowCount(res), sum(map_int(pieces, nrow)))

    remaining <- nrow(data$result) - sum(map_int(pieces, nrow))
    pieces <- c(pieces, list(check_df(dbFetch(res, n = 3))))
    expect_equal(nrow(pieces[[3]]), min(3L, remaining))
    expect_equal(dbGetRowCount(res), sum(map_int(pieces, nrow)))

    pieces <- c(pieces, list(check_arrow(dbFetchArrowChunk(res))))
    expect_equal(dbGetRowCount(res), sum(map_int(pieces, nrow)))

    pieces <- c(pieces, list(check_df(dbFetch(res))))
    expect_equal(dbGetRowCount(res), nrow(data$result))
    expect_true(dbHasCompleted(res))

    expect_mixed_fetch_pieces(pieces, data$result, pieces[[1]])
    expect_invisible_true(dbClearResult(res))
    res <- NULL
  },

  #
  NULL
)

# Writes the table that the specs for successful mixed fetches read.
# It has more rows than the 256 rows that DBI's default dbFetchArrowChunk() method fetches,
# so that the first Arrow chunk usually leaves rows for the fetches that follow it.
# The table is removed by the `table_name` fixture of run_tests().
# Returns the query that reads the table in order and the data frame it is expected to return.
write_mixed_fetch_table <- function(con, table_name, n = 3000L) {
  result <- data.frame(
    a = seq_len(n) + 0.5,
    b = sprintf("%04d", seq_len(n)),
    stringsAsFactors = FALSE
  )
  dbWriteTable(con, table_name, result)
  query <- paste0("SELECT * FROM ", dbQuoteIdentifier(con, table_name), " ORDER BY a")
  list(query = query, result = result)
}

# Checks the data frames fetched from one result with a mix of dbFetch() and Arrow fetches.
# Each piece must have the column types of `df_piece`, a data frame returned by dbFetch(),
# because rbind() would silently coerce an integer column to a double one.
# Together, the pieces must return every row of the expected data frame exactly once and in order.
# Both checks form one expectation, so that the helper can be tested with expect_success() and expect_failure().
expect_mixed_fetch_pieces <- function(pieces, result, df_piece) {
  types <- map(pieces, map, class)
  rows <- unrowname(do.call(rbind, pieces))
  expect_equal(
    list(types = types, rows = rows),
    list(types = rep(list(map(df_piece, class)), length(pieces)), rows = result)
  )
}
