fetch_dbi_generics <- function() {
  dbi <- asNamespace("DBI")

  dbi_generics <- grep("^[.]__T__db", getNamespaceExports(dbi), value = TRUE)
  clean_dbi_generics <- gsub("^[.]__T__(.*):DBI$", "\\1", dbi_generics)
  active_dbi_generics <- setdiff(clean_dbi_generics, c(
    "dbDriver",
    "dbUnloadDriver",
    "dbListConnections",
    "dbListResults",
    "dbSetDataMappings",
    "dbGetException",
    "dbCallProc",
    "dbGetConnectArgs"
  ))
  dbi_names <- sort(c(active_dbi_generics, "Id"))
  dbi_names
}

# Returns the generics that DBItest knows but the installed DBI does not export.
# Generics that DBI exports but DBItest does not know yet are ignored,
# so that a DBI release that adds a generic does not break a released DBItest;
# create_generics() adds them to DBItest's list at DBItest's own pace.
# dbClearArrowChunk() is exported only from DBI 1.4.0 on, so it is not reported for older DBI.
missing_dbi_generics <- function(known = all_dbi_generics(), exported = fetch_dbi_generics()) {
  if (!("dbClearArrowChunk" %in% exported)) {
    known <- setdiff(known, "dbClearArrowChunk")
  }
  setdiff(known, exported)
}

create_generics <- function() {
  withr::local_collate("C")

  dbi_names <- fetch_dbi_generics()
  text <- paste0(
    "# Created by create_generics(), do not edit by hand\nall_dbi_generics <- function() {\n  c(\n",
    paste0('    "', dbi_names, '",\n', collapse = ""),
    "    NULL\n  )\n}"
  )
  writeLines(text, "R/generics.R")
}
