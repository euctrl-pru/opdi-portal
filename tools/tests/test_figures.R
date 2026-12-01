# Run: Rscript tools/tests/test_figures.R  (exits 1 on failure)
source("R/figures.R")
fail <- function(msg) { message("FAIL: ", msg); quit(status = 1) }
html <- as.character(opdi_figures(Flights = "+79M", Period = "01/2022 - 09/2026"))
if (lengths(regmatches(html, gregexpr('class="opdi-figure"', html))) != 2) fail("two figures expected")
if (regexpr("Flights", html) > regexpr("Period", html)) fail("labels out of order")
if (!grepl("+79M", html, fixed = TRUE)) fail("value missing")
for (missing in list(NA, NULL, "")) {
  h <- as.character(opdi_figures(Sensors = missing))
  if (!grepl(">TBA<", h, fixed = TRUE)) fail("missing value must render TBA")
}
cat("ok\n")
