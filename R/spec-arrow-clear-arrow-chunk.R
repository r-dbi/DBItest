#' spec_arrow_clear_arrow_chunk
#' @family Arrow specifications
#' @usage NULL
#' @format NULL
#' @keywords NULL
spec_arrow_clear_arrow_chunk <- list(
  arrow_clear_arrow_chunk_formals = function() {
    dbClearArrowChunk <- dbi_clear_arrow_chunk()

    # <establish formals of described functions>
    expect_named(formals(dbClearArrowChunk), c("res", "chunk", "..."))
  },

  arrow_clear_arrow_chunk_return = function(ctx, con) {
    skip_if_not_dbitest(ctx, "1.9.0.1")
    dbClearArrowChunk <- dbi_clear_arrow_chunk()

    #' @return
    #' `dbClearArrowChunk()` returns `TRUE`, invisibly.
    query <- trivial_query()
    res <- local_result(dbSendQueryArrow(con, query))
    chunk <- dbFetchArrowChunk(res)
    expect_invisible_true(dbClearArrowChunk(res, chunk))
  },

  #'
  arrow_clear_arrow_chunk_missing = function(ctx, con) {
    skip_if_not_dbitest(ctx, "1.9.0.1")
    dbClearArrowChunk <- dbi_clear_arrow_chunk()

    #' @section Failure modes:
    #' An attempt to call `dbClearArrowChunk()` without a chunk raises an error.
    query <- trivial_query()
    res <- local_result(dbSendQueryArrow(con, query))
    expect_error(dbClearArrowChunk(res))
  },

  arrow_clear_arrow_chunk_data_frame = function(ctx, con) {
    skip_if_not_dbitest(ctx, "1.9.0.1")
    dbClearArrowChunk <- dbi_clear_arrow_chunk()

    #' @section Specification:
    #' A data frame created with [as.data.frame()] from a chunk returned by [dbFetchArrowChunk()]
    #' remains valid after the chunk has been cleared.
    query <- trivial_query(25, .ctx = ctx, .order_by = "a")
    result <- trivial_df(25)

    res <- local_result(dbSendQueryArrow(con, query))
    chunk <- dbFetchArrowChunk(res)
    rows <- as.data.frame(chunk)
    dbClearArrowChunk(res, chunk)
    gc()

    expect_equal(rows, head(result, nrow(rows)))
  },

  arrow_clear_arrow_chunk_fetch = function(ctx, con) {
    skip_if_not_dbitest(ctx, "1.9.0.1")
    dbClearArrowChunk <- dbi_clear_arrow_chunk()

    #' The result set is unaffected:
    #' further chunks can be fetched with [dbFetchArrowChunk()] after a chunk has been cleared,
    #' and all rows of the result are returned.
    query <- trivial_query(25, .ctx = ctx, .order_by = "a")
    result <- trivial_df(25)

    res <- local_result(dbSendQueryArrow(con, query))

    chunks <- list()
    while (!dbHasCompleted(res)) {
      chunk <- dbFetchArrowChunk(res)
      chunks <- c(chunks, list(as.data.frame(chunk)))
      dbClearArrowChunk(res, chunk)
    }
    expect_true(dbIsValid(res))

    rows <- unrowname(do.call(rbind, chunks))
    expect_equal(rows, result)
  },

  arrow_clear_arrow_chunk_twice = function(ctx, con) {
    skip_if_not_dbitest(ctx, "1.9.0.1")
    dbClearArrowChunk <- dbi_clear_arrow_chunk()

    #' Clearing a chunk that has already been cleared is harmless.
    query <- trivial_query()
    res <- local_result(dbSendQueryArrow(con, query))
    chunk <- dbFetchArrowChunk(res)
    expect_invisible_true(dbClearArrowChunk(res, chunk))
    expect_invisible_true(dbClearArrowChunk(res, chunk))
  },

  arrow_clear_arrow_chunk_closed = function(ctx, con) {
    skip_if_not_dbitest(ctx, "1.9.0.1")
    dbClearArrowChunk <- dbi_clear_arrow_chunk()

    #' A chunk can also be cleared after the result set has been closed with [dbClearResult()].
    query <- trivial_query()
    res <- dbSendQueryArrow(con, query)
    chunk <- dbFetchArrowChunk(res)
    dbClearResult(res)
    expect_invisible_true(dbClearArrowChunk(res, chunk))
  },

  #
  NULL
)

# Returns DBI's dbClearArrowChunk() generic, or skips the calling test.
# The generic is new in DBI 1.4.0, so it is looked up at run time:
# DBItest still supports older DBI versions that lack it,
# and a direct reference would not resolve there.
dbi_clear_arrow_chunk <- function() {
  if (!("dbClearArrowChunk" %in% getNamespaceExports("DBI"))) {
    skip("DBI does not export dbClearArrowChunk(), DBI >= 1.4.0 is required")
  }
  getExportedValue("DBI", "dbClearArrowChunk")
}
