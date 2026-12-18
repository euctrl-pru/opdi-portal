# The open-source projects of the PRC Data Challenges: the public repositories
# in the GitHub organisation of each edition, counted when the site is rendered.
# The organisations' `.github` repository (their profile page) is not a project
# and is not counted.
#
# When GitHub cannot be reached, the last counts saved in
# data/challenges/repos.json are used; without that file, the counts are NA.
# A GITHUB_TOKEN in the environment (as in GitHub Actions) raises the API's
# rate limit, but is not needed for a few requests.

suppressPackageStartupMessages({
  library(httr2)
  library(jsonlite)
})

if (!exists("opdi_project_root")) {
  opdi_project_root <- function(start = getwd()) {
    d <- normalizePath(start, mustWork = FALSE)
    for (i in 1:6) {
      if (file.exists(file.path(d, "_quarto.yml"))) return(d)
      parent <- dirname(d)
      if (parent == d) break
      d <- parent
    }
    start
  }
}

CHALLENGE_REPOS_CACHE <- file.path(opdi_project_root(), "data", "challenges", "repos.json")

# The number of public repositories of one organisation, without `.github`.
.count_org_repos <- function(org) {
  n <- 0L
  page <- 1L
  repeat {
    req <- request(sprintf("https://api.github.com/orgs/%s/repos", org)) |>
      req_url_query(type = "public", per_page = 100, page = page) |>
      req_headers(Accept = "application/vnd.github+json") |>
      req_user_agent("opdi-portal") |>
      req_timeout(20)
    token <- Sys.getenv("GITHUB_TOKEN")
    if (nzchar(token)) req <- req_auth_bearer_token(req, token)
    repos <- resp_body_json(req_perform(req))
    if (length(repos) == 0) break
    names <- vapply(repos, function(r) r$name, character(1))
    n <- n + sum(names != ".github")
    if (length(repos) < 100) break
    page <- page + 1L
  }
  n
}

# One row per edition: year, organisation URL, number of projects.
challenge_repos <- function(cfg = portal_cfg) {
  items <- Filter(function(x) !is.null(x$github), cfg$challenges$items)
  out <- data.frame(
    year = vapply(items, function(x) as.integer(x$year), integer(1)),
    url = vapply(items, function(x) x$github, character(1)),
    repos = NA_integer_
  )
  fetched <- tryCatch({
    out$repos <- vapply(sub(".*github.com/", "", out$url), .count_org_repos, integer(1))
    TRUE
  }, error = function(e) {
    message("challenge_repos: GitHub not reachable (", conditionMessage(e), "); using the cache")
    FALSE
  })
  if (fetched) {
    dir.create(dirname(CHALLENGE_REPOS_CACHE), showWarnings = FALSE, recursive = TRUE)
    write_json(list(read_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
                    editions = out), CHALLENGE_REPOS_CACHE, pretty = TRUE, auto_unbox = TRUE)
  } else if (file.exists(CHALLENGE_REPOS_CACHE)) {
    cached <- fromJSON(CHALLENGE_REPOS_CACHE)$editions
    out$repos <- cached$repos[match(out$year, cached$year)]
  }
  out
}
