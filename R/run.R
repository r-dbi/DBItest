# Core test execution engine that manages the full testing lifecycle for DBI compliance tests.
# This function coordinates test discovery, filtering, execution, and cleanup for database interface testing.
# It handles context validation, test selection based on skip/run_only patterns, and manages database connections.
# The function executes each test in isolation with proper setup and teardown of resources.
run_tests <- function(ctx, tests, skip, run_only, test_suite) {
  tests_sym <- enexpr(tests)
  stopifnot(is_symbol(tests_sym))
  tests_qual <- call2(":::", sym("DBItest"), tests_sym)

  "!DEBUG run_tests(`test_suite`)"

  if (is.null(ctx)) {
    stop("Need to call make_context() to use the test_...() functions.", call. = FALSE)
  }
  if (!inherits(ctx, "DBItest_context")) {
    stop("ctx must be a DBItest_context object created by make_context().", call. = FALSE)
  }

  check_character(skip, allow_null = TRUE)
  check_character(run_only, allow_null = TRUE)
  check_string(test_suite, allow_null = FALSE)
  check_function(ctx$tweaks$test_setup, allow_null = TRUE, arg = "test_setup")

  test_context <- paste0(
    "DBItest", if (!is.null(ctx$name)) paste0("[", ctx$name, "]"),
    ": ", test_suite
  )

  tests <- compact(tests)
  tests <- get_run_only_tests(tests, run_only)

  if (is.null(skip)) {
    skip <- ctx$default_skip
  }

  test_names <- names(tests)

  skipped <- get_skip_names(skip)
  skip_flag <- names(tests) %in% skipped

  if (length(tests) > 0) {
    # Before the connection, so that the hook's cleanup runs after the disconnect
    call_test_setup(ctx, group_setup_name(test_suite), environment())
    global_con <- local_connection(ctx)
  }

  ok <- vapply(
    seq_along(tests),
    function(test_idx) {
      test_name <- test_names[[test_idx]]
      if (skip_flag[[test_idx]]) {
        FALSE
      } else {
        test_fun <- tests[[test_idx]]
        fmls <- formals(test_fun)

        test_that(paste0(test_context, ": ", test_name), {
          # Must come first: deferred actions run in reverse order,
          # so the hook's cleanup runs after all connections and tables of the test are gone
          call_test_setup(ctx, test_name, environment())

          local_table_names(test_name, stable = isTRUE(ctx$tweaks$stable_table_names))

          args <- list()
          if ("ctx" %in% names(fmls)) {
            args <- c(args, list(ctx = expr(ctx)))
          }

          if ("con" %in% names(fmls)) {
            args <- c(args, list(con = expr(global_con)))
          }

          if ("local_con" %in% names(fmls)) {
            local_con <- local_connection(ctx)
            args <- c(args, list(local_con = expr(local_con)))
          }

          if ("closed_con" %in% names(fmls)) {
            closed_con <- local_closed_connection(ctx)
            args <- c(args, list(closed_con = expr(closed_con)))
          }

          if ("invalid_con" %in% names(fmls)) {
            invalid_con <- local_invalid_connection(ctx)
            args <- c(args, list(invalid_con = expr(invalid_con)))
          }

          if ("table_name" %in% names(fmls)) {
            if (is_missing(fmls$table_name)) {
              table_name <- new_table_name()
            } else {
              table_name <- fmls$table_name
            }
            local_remove_test_table(global_con, table_name)
            args <- c(args, list(table_name = table_name))
          }

          # Example of generated expression:
          # > DBItest:::spec_arrow$arrow_append_table_arrow_roundtrip_64_bit_roundtrip(...)
          test_fun_expr <- expr(`$`(!!tests_qual, !!test_name)(!!!args))
          expect_warning(
            eval(test_fun_expr), NA
          )
        })
      }
    },
    logical(1L)
  )

  if (any(skip_flag)) {
    test_that(paste0(test_context, ": skipped tests"), {
      skip(paste0("DBItest::run_tests(): by request: ", toString(names(tests)[skip_flag])))
    })
  }

  # to isolate test topics
  gc()

  ok
}

# Calls the `test_setup` tweak, if set, for a test or for the connection shared by a group of tests.
call_test_setup <- function(ctx, name, frame) {
  test_setup <- ctx$tweaks$test_setup
  if (is.null(test_setup)) {
    return(invisible())
  }

  try_fetch(
    test_setup(name, frame),
    error = function(cnd) {
      abort(paste0("The `test_setup` tweak failed for \"", name, "\"."), parent = cnd)
    }
  )
  invisible()
}

# The name that the `test_setup` tweak gets for the connection shared by a group of tests,
# e.g. "group-getting-started" for "Getting started".
# Test names are made of lowercase letters, digits and underscores,
# the hyphen keeps group names apart from them.
group_setup_name <- function(test_suite) {
  paste0("group-", gsub("[^a-z0-9]+", "-", tolower(test_suite)))
}

# Resolves skip patterns into concrete test names for filtering test execution.
# This function takes regex patterns and matches them against all available test names.
# It provides warnings for unused skip patterns and supports numbered test variants.
# Returns a vector of specific test names that should be skipped during execution.
get_skip_names <- function(skip) {
  if (length(skip) == 0L) {
    return(character())
  }
  names_all <- names(spec_all)
  names_all <- names_all[names_all != ""]
  skip_flags_all <- map(paste0("(?:^(?:", skip, ")(?:|_[0-9]+)$)"), grepl, names_all, perl = TRUE)
  skip_used <- map_lgl(skip_flags_all, any)
  if (!all(skip_used)) {
    warning("These skip expressions did not match any test names: ", toString(skip[!skip_used]),
      call. = FALSE
    )
  }

  skip_flag_all <- Reduce(`|`, skip_flags_all)
  skip_tests <- names_all[skip_flag_all]

  skip_tests
}

# Filters the test suite to only include tests matching the run_only patterns.
# This function enables selective test execution by matching test names against patterns.
# It returns a subset of the input tests that match the specified run_only criteria.
# When run_only is NULL, all tests are returned unchanged.
get_run_only_tests <- function(tests, run_only) {
  names_all <- names(tests)
  names_all <- names_all[names_all != ""]
  if (is.null(run_only)) {
    return(tests)
  }

  run_only_flags_all <- map(paste0("(?:^(?:", run_only, ")$)"), grepl, names_all, perl = TRUE)
  run_only_flag_all <- Reduce(`|`, run_only_flags_all)
  run_only_tests <- names_all[run_only_flag_all]

  tests[run_only_tests]
}
