# A row of figures: a large number with a small label under it.
# Styled by .opdi-figures in assets/css/opdi.scss.
#
#   opdi_figures(Flights = "+79M", Period = "01/2022 - 09/2026")
#
# A missing value (NULL, NA or "") is shown as "TBA".
opdi_figures <- function(...) {
  values <- list(...)
  figure <- function(label, value) {
    missing <- is.null(value) || length(value) == 0 || isTRUE(is.na(value)) || identical(as.character(value), "")
    htmltools::div(
      class = "opdi-figure",
      htmltools::span(class = "opdi-figure-value", if (missing) "TBA" else as.character(value)),
      htmltools::span(class = "opdi-figure-label", label)
    )
  }
  htmltools::div(class = "opdi-figures", Map(figure, names(values), values))
}
