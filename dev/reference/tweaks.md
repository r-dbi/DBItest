# Tweaks for DBI tests

The tweaks are a way to control the behavior of certain tests.
Currently, you need to search the DBItest source code to understand
which tests are affected by which tweaks. This function is usually
called to set the `tweaks` argument in a
[`make_context()`](https://dbitest.r-dbi.org/dev/reference/context.md)
call.

## Usage

``` r
tweaks(
  ...,
  constructor_name = NULL,
  constructor_relax_args = FALSE,
  strict_identifier = FALSE,
  omit_blob_tests = FALSE,
  current_needs_parens = FALSE,
  union = function(x) paste(x, collapse = " UNION "),
  placeholder_pattern = NULL,
  logical_return = identity,
  date_cast = function(x) paste0("date('", x, "')"),
  time_cast = function(x) paste0("time('", x, "')"),
  timestamp_cast = function(x) paste0("timestamp('", x, "')"),
  blob_cast = identity,
  date_typed = TRUE,
  time_typed = TRUE,
  timestamp_typed = TRUE,
  temporary_tables = TRUE,
  list_temporary_tables = TRUE,
  allow_na_rows_affected = FALSE,
  is_null_check = function(x) paste0("(", x, " IS NULL)"),
  create_table_as = function(table_name, query = trivial_query()) paste0("CREATE TABLE ",
    table_name, " AS ", query),
  create_table_empty = function(table_name) paste0("CREATE TABLE ", table_name,
    " (a integer)"),
  dbitest_version = "1.7.1",
  table_name = NULL,
  server_time = function() Sys.time(),
  test_setup = NULL
)
```

## Arguments

- ...:

  `[any]`  
  Unknown tweaks are accepted, with a warning. The ellipsis also makes
  sure that you only can pass named arguments.

- constructor_name:

  `[character(1)]`  
  Name of the function that constructs the `Driver` object.

- constructor_relax_args:

  `[logical(1)]`  
  If `TRUE`, allow a driver constructor with default values for all
  arguments; otherwise, require a constructor with empty argument list
  (default).

- strict_identifier:

  `[logical(1)]`  
  Set to `TRUE` if the DBMS does not support arbitrarily-named
  identifiers even when quoting is used.

- omit_blob_tests:

  `[logical(1)]`  
  Set to `TRUE` if the DBMS does not support a `BLOB` data type.

- current_needs_parens:

  `[logical(1)]`  
  Set to `TRUE` if the SQL functions `current_date`, `current_time`, and
  `current_timestamp` require parentheses.

- union:

  `[function(character)]`  
  Function that combines several subqueries into one so that the
  resulting query returns the concatenated results of the subqueries

- placeholder_pattern:

  `[character]`  
  A pattern for placeholders used in
  [`dbBind()`](https://dbi.r-dbi.org/reference/dbBind.html), e.g.,
  `"?"`, `"$1"`, or `":name"`. See
  [`make_placeholder_fun()`](https://dbitest.r-dbi.org/dev/reference/make_placeholder_fun.md)
  for details.

- logical_return:

  `[function(logical)]`  
  A vectorized function that converts logical values to the data type
  returned by the DBI backend.

- date_cast:

  `[function(character)]`  
  A vectorized function that creates an SQL expression for coercing a
  string to a date value.

- time_cast:

  `[function(character)]`  
  A vectorized function that creates an SQL expression for coercing a
  string to a time value.

- timestamp_cast:

  `[function(character)]`  
  A vectorized function that creates an SQL expression for coercing a
  string to a timestamp value.

- blob_cast:

  `[function(character)]`  
  A vectorized function that creates an SQL expression for coercing a
  string to a blob value.

- date_typed:

  `[logical(1L)]`  
  Set to `FALSE` if the DBMS doesn't support a dedicated type for dates.

- time_typed:

  `[logical(1L)]`  
  Set to `FALSE` if the DBMS doesn't support a dedicated type for times.

- timestamp_typed:

  `[logical(1L)]`  
  Set to `FALSE` if the DBMS doesn't support a dedicated type for
  timestamps.

- temporary_tables:

  `[logical(1L)]`  
  Set to `FALSE` if the DBMS doesn't support temporary tables.

- list_temporary_tables:

  `[logical(1L)]`  
  Set to `FALSE` if the DBMS doesn't support listing temporary tables.

- allow_na_rows_affected:

  `[logical(1L)]`  
  Set to `TRUE` to allow
  [`dbGetRowsAffected()`](https://dbi.r-dbi.org/reference/dbGetRowsAffected.html)
  to return `NA`.

- is_null_check:

  `[function(character)]`  
  A vectorized function that creates an SQL expression for checking if a
  value is `NULL`.

- create_table_as:

  `[function(character(1), character(1))]`  
  A function that creates an SQL expression for creating a table from an
  SQL expression.

- create_table_empty:

  `[function(character(1))]`  
  A function that creates an SQL expression for creating an empty table
  with a single integer column named 'a'.

- dbitest_version:

  `[character(1)]`  
  Compatible DBItest version, default: "1.7.1".

- table_name:

  `[function(name, index = NULL)]`  
  A function that returns the name for a new test table as a single
  non-empty string. It is called with the name of the test, such as
  `"roundtrip_date"`. If a test needs more than one name, `index` is 2,
  3, and so on for the later ones. The default (`NULL`) ignores both
  arguments and returns a random name. To get the same names in every
  run, for example to record and replay the traffic of a backend, use
  `function(name, index = NULL) paste(c("dbit", name, index), collapse = "_")`.
  Names must be distinct within a run and short enough for the database.
  With fixed names, do not run the tests twice at the same time against
  one database, and remove tables that an interrupted run has left
  behind. A few tests always use fixed names such as `dbit03`.

- server_time:

  `[function()]`  
  A function that returns the time of the database server as a `POSIXct`
  value, used to check the results of `current_date` and
  `current_timestamp`. It is called each time a test needs the time. The
  default returns the current time. A backend that replays recorded
  results returns the time at which the recording started: a timestamp
  may be later than this time by any amount, but at most two seconds
  earlier, and a date may differ from its date in the local time zone by
  one day.

- test_setup:

  `[function(name, frame)]`  
  A function that is called before a test, or `NULL` (default). A
  backend can use it, for example, to record the traffic of exactly this
  test, or to replay it without a server. `name` identifies what is
  about to run. `frame` is an environment that is exited when this unit
  ends, register cleanup with `withr::defer(..., envir = frame)` or use
  `withr::local_*(.local_envir = frame)`.

  The function is called first thing in each test that `skip` does not
  exclude, also in a test that goes on to skip itself, with the name of
  the test, so that the cleanup runs after the connections of the test
  are closed and its tables are removed. It is also called before
  opening the connection that the tests of a group share, with
  `"group-"` followed by the name of the group, such as
  `"group-getting-started"`; this unit lasts as long as the group. All
  names consist of lowercase letters, digits, `_` and `-`, only group
  names contain a `-`, and they are short enough to be used as file
  names. No two calls within one run of
  [`test_all()`](https://dbitest.r-dbi.org/dev/reference/test_all.md)
  get the same name, while separate calls, such as of
  [`test_some()`](https://dbitest.r-dbi.org/dev/reference/test_all.md),
  use the name of a group again.

  An error in the function fails the test. An error before the shared
  connection stops the run. A warning in the function is reported for
  the test, which goes on, and
  [`testthat::skip()`](https://testthat.r-lib.org/reference/skip.html)
  skips the test; before the shared connection, both reach the caller of
  the test function, and `skip()` ends that call.

## Value

A named list of class `DBItest_tweaks` that holds every tweak with a
non-empty value, defaults included.

## Examples

``` r
if (FALSE) { # \dontrun{
make_context(..., tweaks = tweaks(strict_identifier = TRUE))
} # }
```
