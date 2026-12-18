# Figures of the accuracy pages, read at render time from
# assets/pages/accuracy_numbers.csv. tools/gen_accuracy_tables.py writes that
# file from the tables in assets/accuracy/ (made by tools/accuracy), and
# tools/check_site.py checks the pages against it, so a page that takes its
# figures from here always shows those of the latest tables.
#
#   source("../../R/accuracy_numbers.R")      # from a page under content/accuracy/
#   acc_num("adep_missing")                    # "25.5 %"
#   acc_num("aobt_median", " s", digits = 0)   # "65 s"

ACCURACY_NUMBERS <- "../../assets/pages/accuracy_numbers.csv"

acc_numbers <- local({
  cache <- NULL
  function(path = ACCURACY_NUMBERS) {
    if (is.null(cache)) cache <<- utils::read.csv(path, stringsAsFactors = FALSE, encoding = "UTF-8")
    cache
  }
})

#' The value of a registered figure, as a number. Stops the render when the
#' figure is not registered, so a renamed figure cannot go missing quietly.
acc_value <- function(id, page = "accuracy/limitations") {
  t <- acc_numbers()
  v <- t$value[t$page == page & t$measure_id == id]
  if (length(v) != 1) stop(sprintf("no single figure '%s' for page %s in %s", id, page, ACCURACY_NUMBERS))
  as.numeric(v)
}

#' The value of a registered figure, rounded to `digits`, with thousands
#' separators and `unit` appended (" %" by default).
acc_num <- function(id, unit = " %", digits = 1, page = "accuracy/limitations") {
  paste0(formatC(acc_value(id, page), format = "f", digits = digits, big.mark = ","), unit)
}
