# The period and the number of flights of the published release, read from
# the release's catalogue on S3 when the site is rendered.
#
# The pipeline writes `<release>/published/catalogue.parquet`, one row per
# published day (`day`, `flights`, `events`). This file reads it, keeps the
# first and last day and the totals of `flights` and `events`, and stores them in
# data/release/catalogue.json. When S3 cannot be reached (no key, no network)
# the last stored values are used, so a render never fails on it.
#
# Settings, from the environment or .env (see R/portal_config.R):
#   OPDI_RELEASE_URL       the release folder, e.g. s3://bucket/opdi/v2.0.0,
#                          or a local folder
#   OPDI_S3_ENDPOINT       the S3 endpoint, when it is not AWS itself
#   AWS_ACCESS_KEY_ID,     the key for the release
#   AWS_SECRET_ACCESS_KEY

if (!exists("opdi_project_root")) {
  opdi_project_root <- function(start = getwd()) {
    d <- normalizePath(start, mustWork = FALSE)
    repeat {
      if (file.exists(file.path(d, "_quarto.yml"))) return(d)
      parent <- dirname(d)
      if (identical(parent, d)) return(normalizePath(start, mustWork = FALSE))
      d <- parent
    }
  }
}

RELEASE_CACHE <- file.path(opdi_project_root(), "data", "release", "catalogue.json")
#: The flights and events of every published day, for the calendar of the
#: Data overview; written with RELEASE_CACHE.
RELEASE_DAYS_CACHE <- file.path(opdi_project_root(), "data", "release", "days.csv")

# Read the catalogue from S3. Returns NULL, with a message, when it cannot.
read_release_catalogue <- function() {
  url <- Sys.getenv("OPDI_RELEASE_URL", unset = "")
  if (!nzchar(url)) {
    message("release_stats: OPDI_RELEASE_URL is not set; using the stored values.")
    return(NULL)
  }
  if (!requireNamespace("arrow", quietly = TRUE)) {
    message("release_stats: the arrow package is missing; using the stored values.")
    return(NULL)
  }
  if (!grepl("^s3a?://", url)) {
    # A local release folder.
    local <- file.path(sub("/+$", "", url), "published", "catalogue.parquet")
    return(tryCatch(arrow::read_parquet(local, col_select = c("day", "flights", "events")),
                    error = function(e) {
                      message("release_stats: could not read ", local, "; using the stored values.")
                      NULL
                    }))
  }
  path <- paste0(sub("/+$", "", sub("^s3a?://", "", url)), "/published/catalogue.parquet")
  endpoint <- Sys.getenv("OPDI_S3_ENDPOINT", unset = "")
  tryCatch({
    args <- list(
      access_key = Sys.getenv("AWS_ACCESS_KEY_ID"),
      secret_key = Sys.getenv("AWS_SECRET_ACCESS_KEY"),
      connect_timeout = 10, request_timeout = 30
    )
    if (nzchar(endpoint)) {
      args$endpoint_override <- sub("^https?://", "", endpoint)
      args$scheme <- if (startsWith(endpoint, "http://")) "http" else "https"
    }
    fs <- do.call(arrow::S3FileSystem$create, args)
    arrow::read_parquet(fs$path(path), col_select = c("day", "flights", "events"))
  }, error = function(e) {
    message("release_stats: could not read the catalogue (", conditionMessage(e),
            "); using the stored values.")
    NULL
  })
}

# The figures of the release: first_day, last_day (Date), flights, events
# and days (numbers), read_at (text). Read from S3 and stored; NULL when neither
# S3 nor the stored file has them.
release_stats <- function() {
  cat_df <- read_release_catalogue()
  if (!is.null(cat_df) && nrow(cat_df) > 0) {
    days <- as.Date(cat_df$day)
    stats <- list(
      first_day = format(min(days)),
      last_day = format(max(days)),
      flights = sum(as.numeric(cat_df$flights), na.rm = TRUE),
      events = sum(as.numeric(cat_df$events), na.rm = TRUE),
      days = length(unique(days)),
      read_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")
    )
    dir.create(dirname(RELEASE_CACHE), recursive = TRUE, showWarnings = FALSE)
    jsonlite::write_json(stats, RELEASE_CACHE, auto_unbox = TRUE, pretty = TRUE, digits = NA)
    per_day <- data.frame(day = format(days), flights = as.numeric(cat_df$flights),
                          events = as.numeric(cat_df$events))
    per_day <- per_day[order(per_day$day), ]
    utils::write.csv(per_day, RELEASE_DAYS_CACHE, row.names = FALSE)
  } else if (file.exists(RELEASE_CACHE)) {
    stats <- jsonlite::read_json(RELEASE_CACHE)
  } else {
    return(NULL)
  }
  stats$first_day <- as.Date(stats$first_day)
  stats$last_day <- as.Date(stats$last_day)
  stats
}

# A number of flights as the home page writes it: "+412M", "+950k".
release_flights_label <- function(n) {
  if (n >= 1e6) paste0("+", floor(n / 1e6), "M")
  else if (n >= 1e3) paste0("+", floor(n / 1e3), "k")
  else format(n, big.mark = ",")
}

#: Every event carries two measurements: the distance flown and the time
#: passed since the start of the track.
MEASUREMENTS_PER_EVENT <- 2

# A large count, short: "21.2M", "812M", "1.62B".
release_count_label <- function(n) {
  if (is.null(n) || is.na(n)) return("to be announced")
  if (n >= 1e9) sprintf("%.2fB", n / 1e9)
  else if (n >= 1e8) sprintf("%.0fM", n / 1e6)
  else if (n >= 1e6) sprintf("%.1fM", n / 1e6)
  else if (n >= 1e3) sprintf("%.0fk", n / 1e3)
  else format(n)
}

# The period covered, as the home page and the Data overview write it:
# the month of the first day, to now ("06/2026–now").
release_period_label <- function(first) {
  paste0(format(first, "%m/%Y"), "\u2013now")
}

# The flights and events of every published day (day as Date), as stored by
# release_stats(); NULL when nothing is stored. Call release_stats() first.
release_days <- function() {
  if (!file.exists(RELEASE_DAYS_CACHE)) return(NULL)
  d <- utils::read.csv(RELEASE_DAYS_CACHE)
  d$day <- as.Date(d$day)
  d
}
