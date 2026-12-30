#' Tweaks for DBI tests
#'
#' The tweaks are a way to control the behavior of certain tests.
#' Currently, you need to search the \pkg{DBItest} source code to understand which tests are affected by which tweaks.
#' This function is usually called to set the `tweaks` argument in a [make_context()] call.
#'
#' @return A named list of class `DBItest_tweaks` that holds every tweak with a non-empty value, defaults included.
#' @name tweaks
#' @aliases NULL
#' @examples
#' \dontrun{
#' make_context(..., tweaks = tweaks(strict_identifier = TRUE))
#' }
{ # nolint: brace_linter.
  tweak_names <- alist(
    #' @param ... `[any]`\cr
    #'   Unknown tweaks are accepted, with a warning.
    #'   The ellipsis also makes sure that you only can pass named arguments.
    "..." = ,

    #' @param constructor_name `[character(1)]`\cr
    #'   Name of the function that constructs the `Driver` object.
    "constructor_name" = NULL,

    #' @param constructor_relax_args `[logical(1)]`\cr
    #'   If `TRUE`, allow a driver constructor with default values for all arguments;
    #'   otherwise, require a constructor with empty argument list (default).
    "constructor_relax_args" = FALSE,

    #' @param strict_identifier `[logical(1)]`\cr
    #'   Set to `TRUE` if the DBMS does not support arbitrarily-named identifiers even when quoting is used.
    "strict_identifier" = FALSE,

    #' @param omit_blob_tests `[logical(1)]`\cr
    #'   Set to `TRUE` if the DBMS does not support a `BLOB` data type.
    "omit_blob_tests" = FALSE,

    #' @param current_needs_parens `[logical(1)]`\cr
    #'   Set to `TRUE` if the SQL functions `current_date`,
    #'   `current_time`, and `current_timestamp` require parentheses.
    "current_needs_parens" = FALSE,

    #' @param union `[function(character)]`\cr
    #'   Function that combines several subqueries into one so that the resulting query returns the concatenated results of the subqueries
    "union" = function(x) paste(x, collapse = " UNION "),

    #' @param placeholder_pattern `[character]`\cr
    #'   A pattern for placeholders used in [dbBind()], e.g.,
    #'   `"?"`, `"$1"`, or `":name"`.
    #'   See [make_placeholder_fun()] for details.
    "placeholder_pattern" = NULL,

    #' @param logical_return `[function(logical)]`\cr
    #'   A vectorized function that converts logical values to the data type returned by the DBI backend.
    "logical_return" = identity,

    #' @param date_cast `[function(character)]`\cr
    #'   A vectorized function that creates an SQL expression for coercing a string to a date value.
    "date_cast" = function(x) paste0("date('", x, "')"),

    #' @param time_cast `[function(character)]`\cr
    #'   A vectorized function that creates an SQL expression for coercing a string to a time value.
    "time_cast" = function(x) paste0("time('", x, "')"),

    #' @param timestamp_cast `[function(character)]`\cr
    #'   A vectorized function that creates an SQL expression for coercing a string to a timestamp value.
    "timestamp_cast" = function(x) paste0("timestamp('", x, "')"),

    #' @param blob_cast `[function(character)]`\cr
    #'   A vectorized function that creates an SQL expression for coercing a string to a blob value.
    "blob_cast" = identity,

    #' @param date_typed `[logical(1L)]`\cr
    #'   Set to `FALSE` if the DBMS doesn't support a dedicated type for dates.
    "date_typed" = TRUE,

    #' @param time_typed `[logical(1L)]`\cr
    #'   Set to `FALSE` if the DBMS doesn't support a dedicated type for times.
    "time_typed" = TRUE,

    #' @param timestamp_typed `[logical(1L)]`\cr
    #'   Set to `FALSE` if the DBMS doesn't support a dedicated type for timestamps.
    "timestamp_typed" = TRUE,

    #' @param temporary_tables `[logical(1L)]`\cr
    #'   Set to `FALSE` if the DBMS doesn't support temporary tables.
    "temporary_tables" = TRUE,

    #' @param list_temporary_tables `[logical(1L)]`\cr
    #'   Set to `FALSE` if the DBMS doesn't support listing temporary tables.
    "list_temporary_tables" = TRUE,

    #' @param allow_na_rows_affected `[logical(1L)]`\cr
    #'   Set to `TRUE` to allow [dbGetRowsAffected()] to return `NA`.
    "allow_na_rows_affected" = FALSE,

    #' @param is_null_check `[function(character)]`\cr
    #'   A vectorized function that creates an SQL expression for checking if a value is `NULL`.
    "is_null_check" = function(x) paste0("(", x, " IS NULL)"),

    #' @param create_table_as `[function(character(1), character(1))]`\cr
    #'   A function that creates an SQL expression for creating a table from an SQL expression.
    "create_table_as" = function(table_name, query = trivial_query()) paste0("CREATE TABLE ", table_name, " AS ", query),

    #' @param create_table_empty `[function(character(1))]`\cr
    #'   A function that creates an SQL expression for creating an empty table with a single integer column named 'a'.
    "create_table_empty" = function(table_name) paste0("CREATE TABLE ", table_name, " (a integer)"),

    #' @param dbitest_version `[character(1)]`\cr
    #'   Compatible DBItest version, default: "1.7.1".
    "dbitest_version" = "1.7.1",

    #' @param table_name `[function(name, index = NULL)]`\cr
    #'   A function that returns the name for a new test table as a single non-empty string.
    #'   It is called with the name of the test, such as `"roundtrip_date"`.
    #'   If a test needs more than one name, `index` is 2, 3, and so on for the later ones.
    #'   The default (`NULL`) ignores both arguments and returns a random name.
    #'   To get the same names in every run,
    #'   for example to record and replay the traffic of a backend, use
    #'   `function(name, index = NULL) paste(c("dbit", name, index), collapse = "_")`.
    #'   Names must be distinct within a run and short enough for the database.
    #'   With fixed names, do not run the tests twice at the same time against one database,
    #'   and remove tables that an interrupted run has left behind.
    #'   A few tests always use fixed names such as `dbit03`.
    "table_name" = NULL,

    #' @param server_time `[function()]`\cr
    #'   A function that returns the time of the database server as a `POSIXct` value,
    #'   used to check the results of `current_date` and `current_timestamp`.
    #'   It is called each time a test needs the time.
    #'   The default returns the current time.
    #'   A backend that replays recorded results returns the time at which the recording started:
    #'   a timestamp may be later than this time by any amount, but at most two seconds earlier,
    #'   and a date may differ from its date in the local time zone by one day.
    "server_time" = function() Sys.time(),

    #' @param test_setup `[function(name, frame)]`\cr
    #'   A function that is called before a test, or `NULL` (default).
    #'   A backend can use it, for example, to record the traffic of exactly this test,
    #'   or to replay it without a server.
    #'   `name` identifies what is about to run.
    #'   `frame` is an environment that is exited when this unit ends,
    #'   register cleanup with `withr::defer(..., envir = frame)`
    #'   or use `withr::local_*(.local_envir = frame)`.
    #'
    #'   The function is called first thing in each test that `skip` does not exclude,
    #'   also in a test that goes on to skip itself, with the name of the test,
    #'   so that the cleanup runs after the connections of the test are closed and its tables are removed.
    #'   It is also called before opening the connection that the tests of a group share,
    #'   with `"group-"` followed by the name of the group, such as `"group-getting-started"`;
    #'   this unit lasts as long as the group.
    #'   All names consist of lowercase letters, digits, `_` and `-`,
    #'   only group names contain a `-`,
    #'   and they are short enough to be used as file names.
    #'   No two calls within one run of [test_all()] get the same name,
    #'   while separate calls, such as of [test_some()], use the name of a group again.
    #'
    #'   An error in the function fails the test.
    #'   An error before the shared connection stops the run.
    #'   A warning in the function is reported for the test, which goes on, and `testthat::skip()` skips the test;
    #'   before the shared connection, both reach the caller of the test function, and `skip()` ends that call.
    "test_setup" = NULL,

    # Dummy argument
    NULL
  )
}

# Removes the tweaks that have an empty value.
# The tweaks that take a function keep every value other than `NULL`,
# so that an unusable value such as `list()` is refused instead of being ignored.
drop_empty_tweaks <- function(x) {
  takes_function <- names(x) %in% c("table_name", "server_time", "test_setup")
  x[lengths(x) > 0L | (takes_function & !vapply(x, is.null, logical(1)))]
}

# A helper function that constructs the tweaks() function in a DRY fashion.
make_tweaks <- function(envir = parent.frame()) {
  fmls <- tweak_names[-length(tweak_names)]

  tweak_quoted <- map(setNames(nm = names(fmls)), as.name)
  tweak_quoted <- c(tweak_quoted)
  list_call <- as.call(c(quote(list), tweak_quoted[-1]))

  fun <- eval(bquote(
    function() {
      unknown <- list(...)
      if (length(unknown) > 0) {
        if (is.null(names(unknown)) || any(names(unknown) == "")) {
          warning("All tweaks must be named", call. = FALSE)
        } else {
          warning("Unknown tweaks: ", toString(names(unknown)), call. = FALSE)
        }
      }
      ret <- .(list_call)
      ret <- drop_empty_tweaks(ret)
      structure(ret, class = "DBItest_tweaks")
    },
    as.environment(list(list_call = list_call))
  ))

  formals(fun) <- fmls
  environment(fun) <- envir
  fun
}

#' @export
#' @rdname tweaks
tweaks <- make_tweaks()

#' @export
format.DBItest_tweaks <- function(x, ...) {
  if (length(x) == 0L) {
    return("DBItest tweaks: Empty")
  }
  c(
    "DBItest tweaks:",
    unlist(mapply(
      function(name, value) {
        paste0("  ", name, ": ", format(value)[1])
      },
      names(x), unclass(x)
    ))
  )
}

#' @export
print.DBItest_tweaks <- function(x, ...) {
  cat(format(x), sep = "\n")
}

#' @export
`$.DBItest_tweaks` <- function(x, tweak) {
  if (!(tweak %in% names(tweak_names))) {
    stop("Tweak not found: ", tweak, call. = FALSE)
  }
  NextMethod()
}
