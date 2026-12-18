# The calendar of published days on the Data overview, in the manner of
# GitHub's contribution graph: one square per day, one row of weeks per year,
# shaded by the number of flights that day.
#
# The render embeds the days of the release catalogue (release_days(),
# R/release_stats.R) as the base. In the browser, assets/js/release-live.js
# then reads the public catalogue of the release from the bucket, adds the
# days that are newer or have changed, draws the calendar and updates the
# figure cards. The public bucket keeps only the last months, so the older
# days always come from the base. Without JavaScript, or when the bucket
# cannot be read, the rendered figures stand.

#: The public catalogue of the release, read by the browser at every visit.
RELEASE_PUBLIC_CATALOGUE <- "https://s3.opensky-network.org/eurocontrol-public/opdi/v2.0.0/catalogue.parquet"

release_calendar <- function(days) {
  if (is.null(days) || !nrow(days)) return(NULL)
  days <- days[!is.na(days$flights), ]
  fmt_n <- function(x) format(round(x), big.mark = ",", scientific = FALSE, trim = TRUE)
  base <- list(
    live_url = RELEASE_PUBLIC_CATALOGUE,
    rendered = format(Sys.Date()),
    days = data.frame(day = format(days$day), flights = days$flights, events = days$events)
  )
  htmltools::tagList(
    htmltools::tags$script(type = "application/json", id = "release-base",
      htmltools::HTML(jsonlite::toJSON(base, dataframe = "rows", auto_unbox = TRUE, digits = NA))),
    htmltools::div(class = "cal", id = "release-calendar",
      htmltools::p(class = "cal-fallback",
        sprintf("%s flights over %d published days, from %s to %s.", fmt_n(sum(days$flights)), nrow(days),
                format(min(days$day), "%d %B %Y"), format(max(days$day), "%d %B %Y")))),
    htmltools::p(class = "cal-status", role = "status"),
    htmltools::tags$script(type = "module", src = "../../assets/js/release-live.js")
  )
}
