get_pkg_path <- function(ctx) {
  pkg_name <- package_name(ctx)
  expect_type(pkg_name, "character")

  pkg_path <- find.package(pkg_name)
  pkg_path
}

utils::globalVariables("con")
utils::globalVariables("con2")

# Creates a database connection that is automatically cleaned up when the local environment exits.
# This function establishes a connection using the provided context and additional arguments.
# It leverages withr::local_db_connection to ensure proper cleanup and resource management.
# The connection is automatically closed when the calling function or test completes.
local_connection <- function(ctx, ..., .local_envir = parent.frame()) {
  con <- connect(ctx, ...)
  withr::local_db_connection(con, .local_envir = .local_envir)
}

# Creates a database connection that is immediately closed for testing invalid connection scenarios.
# This function establishes a connection and then disconnects it before returning.
# It's used in tests that need to verify behavior with closed database connections.
# The returned connection object is in a disconnected state but retains its structure.
local_closed_connection <- function(ctx, ...) {
  con <- connect(ctx, ...)
  dbDisconnect(con)
  con
}

# Creates an invalid connection object for testing error handling with corrupted connections.
# This function creates a connection, closes it, then serializes and deserializes it.
# The serialization process corrupts internal connection state making it truly invalid.
# Used to test how DBI implementations handle severely corrupted connection objects.
local_invalid_connection <- function(ctx, ...) {
  con <- connect(ctx, ...)
  dbDisconnect(con)
  suppressWarnings(unserialize(serialize(con, NULL)))
}

# Calls `dbClearResult()` on `query` after exiting `frame`.
# Ensures automatic cleanup of database result sets when exiting the specified frame.
# This function registers a deferred cleanup action to call dbClearResult on the query result.
# It prevents resource leaks by guaranteeing result set cleanup even if tests fail.
# The cleanup is tied to the calling frame's lifecycle for proper scope management.
local_result <- function(query, frame = caller_env()) {
  res <- query
  withr::defer( # nolint next: unnecessary_nesting_linter. The braces ensure the srcref.
    {
      dbClearResult(res)
    },
    envir = frame
  )
  res
}

# Calls `try_silent(dbRemoveTable())` after exiting `frame`.
# Registers automatic cleanup to remove test tables when exiting the specified frame.
# This function ensures test tables are properly cleaned up after test execution.
# It uses deferred execution to attempt table removal even if the test fails.
# The cleanup is wrapped in try_silent to handle cases where the table doesn't exist.
local_remove_test_table <- function(con, name, frame = caller_env()) {
  table_name <- dbQuoteIdentifier(con, name)
  withr::defer(
    try_silent(
      dbRemoveTable(con, table_name)
    ),
    envir = frame
  )
}

# Provides a standardized test dataset based on the Palmer Penguins data.
# This function selects specific rows from the penguins dataset for consistent testing.
# It converts factor columns to character strings for better DBI compatibility.
# Returns a data.frame suitable for testing database operations and data roundtrips.
get_penguins <- function(ctx) {
  datasets_penguins <- unrowname(palmerpenguins::penguins[c(1, 153, 277), ])
  # FIXME: better handling of DBI backends that do support factors
  datasets_penguins$species <- as.character(datasets_penguins$species)
  datasets_penguins$island <- as.character(datasets_penguins$island)
  datasets_penguins$sex <- as.character(datasets_penguins$sex)
  as.data.frame(datasets_penguins)
}

unrowname <- function(x) {
  rownames(x) <- NULL
  x
}

# Generates unique random table names for test isolation and cleanup.
# This function creates table names with a 'dbit' prefix followed by random letters.
# It helps prevent test interference by ensuring each test uses unique table names.
# The randomization reduces the risk of conflicts in concurrent test execution.
random_table_name <- function(n = 10) {
  # FIXME: Use parallel-safe sequence of numbers
  paste0("dbit", paste(sample(letters, n, replace = TRUE), collapse = ""))
}

# The state behind new_table_name(), maintained by run_tests():
# whether the names are stable, the name of the current test,
# and the number of stable names that the test has asked for so far.
# Outside run_tests() the names are random.
.table_name_state <- new.env(parent = emptyenv())
.table_name_state$stable <- FALSE
.table_name_state$test_name <- ""
.table_name_state$count <- 0L

# Tells new_table_name() about the current test and restarts its count,
# until the calling frame exits.
local_table_names <- function(test_name, stable, frame = caller_env()) {
  old <- as.list(.table_name_state)
  withr::defer(list2env(old, .table_name_state), envir = frame)

  .table_name_state$stable <- stable
  .table_name_state$test_name <- test_name
  .table_name_state$count <- 0L
  invisible()
}

# Returns the name for a new table, "dbit" followed by ten lowercase letters.
# The name is random, unless the `stable_table_names` tweak is set.
# A stable name depends only on the current test and on the number of names it has asked for before,
# so that two runs of a test send the same SQL,
# no matter which other tests run, or in which order.
new_table_name <- function() {
  if (!.table_name_state$stable) {
    return(random_table_name())
  }

  .table_name_state$count <- .table_name_state$count + 1L
  key <- paste0(.table_name_state$test_name, "/", .table_name_state$count)

  paste0(
    "dbit",
    hash_letters(key, multiplier = 257, modulus = 2147483647),
    hash_letters(key, multiplier = 263, modulus = 2147483629)
  )
}

# Maps a string to five lowercase letters with a polynomial hash.
# Written out here because the result must be the same on every platform and R version:
# all intermediate values are integers below 2^53, which doubles represent exactly.
# The moduli are primes below 2^31.
hash_letters <- function(x, multiplier, modulus) {
  hash <- 0
  for (code in utf8ToInt(x)) {
    hash <- (hash * multiplier + code) %% modulus
  }
  # Without this step, keys that differ only in their last character
  # would yield names that differ only in one letter.
  hash <- (hash * 1000003) %% modulus

  paste(letters[(hash %/% 26^(0:4)) %% 26 + 1], collapse = "")
}

# Executes code and silently handles any errors by returning NULL.
# This function is used for cleanup operations that may fail safely.
# It prevents error propagation during resource cleanup in test teardown.
# Returns the result of successful execution or NULL if an error occurs.
try_silent <- function(code) {
  tryCatch(
    code,
    error = function(e) NULL
  )
}

# Validates data frame structure and properties for DBI compliance testing.
# This function performs comprehensive checks on data frame consistency.
# It verifies column lengths are equal, row count matches, and column names are valid.
# Returns the validated data frame or throws descriptive errors for invalid structures.
check_df <- function(df) {
  # Record a failed expectation rather than aborting,
  # so that a backend returning something else fails the test
  # and the remaining expectations still run.
  expect(
    is.data.frame(df),
    sprintf("Expected a data frame, not %s.", obj_type_friendly(df))
  )

  if (length(df) >= 1L) {
    lengths <- unname(lengths(df))
    expect_equal(diff(lengths), rep(0L, length(lengths) - 1L))
    expect_equal(nrow(df), lengths[[1]])
  }

  df_names <- names(df)
  expect_true(all(df_names != ""))
  expect_false(anyNA(df_names))

  df
}

check_arrow <- function(stream, transform = identity) {
  to <- function(schema, ptype) transform(ptype)
  if (inherits(stream, "nanoarrow_array_stream")) {
    on.exit(stream$release())
    df <- nanoarrow::convert_array_stream(stream, to)
  } else if (inherits(stream, "nanoarrow_array")) {
    df <- nanoarrow::convert_array(stream, to)
  } else {
    stop("Unexpected conversion of type ", class(stream), ".", call. = FALSE)
  }

  check_df(df)
}
