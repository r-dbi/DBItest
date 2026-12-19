# nocov start

# Extra items for the release checklist.
# `usethis::use_release_issue()` looks up this unexported function in the namespace
# and adds its bullets to the checklist it generates.
release_bullets <- function() {
  # c() keeps the list of bullets ready for another one.
  # nolint next: unnecessary_concatenation_linter.
  c(
    "Check that every backend that tests against DBItest (r-dbi/RSQLite, r-dbi/RMariaDB, r-dbi/RPostgres, r-dbi/odbc, duckdb/duckdb-r, r-dbi/adbi, r-dbi/RKazam) declares the newest `dbitest_version` tweak (the default is 1.7.1), found by grepping `skip_if_not_dbitest()` in `R/spec-*.R`, and passes this version's specs",
    "Rerun `create_generics()` against the current DBI release, so that generics DBI added since the last release are in DBItest's list of generics and in the `reexport` spec, and gate each new generic in `dbi_generics()` on a new `dbitest_version`"
  )
}

# nocov end
