#!/usr/bin/env Rscript
# ---------------------------------------------------------------------------
# Extract the EUROCONTROL reference data that the accuracy calculation
# (tools/accuracy) compares OPDI with, one calendar month per file:
#
#   apdf_<YYYYMM>.parquet     EUROCONTROL APDF airport data (Airport Operator
#                             Data Flow): off-block, take-off, landing and
#                             in-block times, runway, stand, 40/100 NM crossings
#   flights_<YYYYMM>.parquet  Network Manager flights: departure and destination
#                             airport, aircraft type, route length, times
#
# Uses the eurocontrol R package (github.com/eurocontrol/eurocontrol) and its
# apdf_tidy() and flights_tidy() on the PRISME warehouse. It runs only where
# the warehouse can be reached, with ROracle and the PRU_READ_USR,
# PRU_READ_PWD and PRU_READ_DBNAME environment variables.
#
# The files are EUROCONTROL data: they go to the reference folder outside
# this repository (OPDI_REFERENCE_DIR in .env, by default ../opdi/reference)
# and are never committed to opdi-portal or published with the site.
#
#   Rscript tools/accuracy/extract_references.R 2026-08
#   Rscript tools/accuracy/extract_references.R 2026-06 2026-08   # June to August
#   Rscript tools/accuracy/extract_references.R 2026-08 --force   # replace existing files
#
# A file that already exists is kept and skipped, unless --force is given.
# ---------------------------------------------------------------------------

suppressPackageStartupMessages({
  if (!requireNamespace("eurocontrol", quietly = TRUE)) {
    message("Installing the eurocontrol package from github.com/eurocontrol/eurocontrol ...")
    if (!requireNamespace("remotes", quietly = TRUE)) install.packages("remotes")
    remotes::install_github("eurocontrol/eurocontrol")
  }
  library(eurocontrol)
  library(arrow)
  library(dplyr)
  library(lubridate)
})


# The reference folder: OPDI_REFERENCE_DIR from the environment or .env, else
# ../opdi/reference next to this repository.
reference_dir <- function() {
  if (file.exists(".env")) readRenviron(".env")
  d <- Sys.getenv("OPDI_REFERENCE_DIR", unset = "")
  if (!nzchar(d)) d <- file.path("..", "opdi", "reference")
  if (!dir.exists(d)) {
    stop("Reference folder '", d, "' not found. Set OPDI_REFERENCE_DIR in .env ",
         "to the reference/ folder of your opdi clone.")
  }
  normalizePath(d)
}


# The months to extract: one YYYY-MM, or the first and last of a range.
months_of <- function(args) {
  parse <- function(a) {
    m <- suppressWarnings(ymd(paste0(a, "-01")))
    if (is.na(m)) stop("Could not read '", a, "'. Give months as YYYY-MM, e.g. 2026-08.")
    m
  }
  if (length(args) == 0) stop("Give a month (YYYY-MM) or the first and last month of a range.")
  first <- parse(args[[1]])
  last <- if (length(args) >= 2) parse(args[[2]]) else first
  if (last < first) stop("The last month comes before the first.")
  seq(first, last, by = "1 month")
}


extract_one <- function(label, query, path) {
  message("  ", label, ": querying the warehouse (this can take several minutes) ...")
  t0 <- Sys.time()
  # collect(): these are lazy tables on the warehouse; write_parquet needs them in memory.
  df <- collect(query)
  if (nrow(df) == 0L) {
    warning(label, " returned 0 rows. Has the month been delivered? APDF usually ",
            "arrives in the second month after the month of operation.", immediate. = TRUE)
  }
  write_parquet(df, path)
  message("    ", format(nrow(df), big.mark = ","), " rows in ",
          format(round(difftime(Sys.time(), t0, units = "mins"), 1)), " -> ", path)
  nrow(df)
}


main <- function(argv) {
  message("extract_references.R: EUROCONTROL APDF and Network Manager extracts")
  force <- "--force" %in% argv
  months <- months_of(setdiff(argv, "--force"))
  out <- reference_dir()
  message("Reference folder: ", out)

  conn <- NULL
  on.exit(if (!is.null(conn)) try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

  for (i in seq_along(months)) {
    month <- months[[i]]
    # One calendar month at a time: apdf_tidy() filters on the movement time
    # and on the delivery month (SRC_DATE_FROM) with the same window, so a
    # wider window silently drops movements.
    wef <- format(month, "%Y-%m-%d")
    til <- format(month %m+% months(1), "%Y-%m-%d")
    tag <- format(month, "%Y%m")
    apdf_path <- file.path(out, sprintf("apdf_%s.parquet", tag))
    flights_path <- file.path(out, sprintf("flights_%s.parquet", tag))
    todo <- c(apdf = force || !file.exists(apdf_path), flights = force || !file.exists(flights_path))
    message("\n", format(month, "%B %Y"), " (", wef, " to ", til, ", exclusive)")
    if (!any(todo)) {
      message("  both files exist; kept (use --force to replace them)")
      next
    }
    if (is.null(conn)) {
      message("  connecting to the PRISME warehouse ...")
      conn <- db_connection(schema = "PRU_READ")
      message("  connected")
    }
    if (todo[["apdf"]]) {
      extract_one("apdf_tidy", apdf_tidy(conn = conn, wef = wef, til = til), apdf_path)
    } else {
      message("  ", basename(apdf_path), " exists; kept")
    }
    if (todo[["flights"]]) {
      extract_one("flights_tidy", flights_tidy(conn = conn, wef = wef, til = til), flights_path)
    } else {
      message("  ", basename(flights_path), " exists; kept")
    }
  }
  message("\nDone. In the opdi clone, add new files through git-lfs (see reference/README.md).")
  invisible(NULL)
}


main(commandArgs(trailingOnly = TRUE))
