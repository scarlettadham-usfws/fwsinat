# Internal helpers for the iNaturalist API (https://api.inaturalist.org).
#
# iNaturalist asks API users to stay at or below about 1 request per second and
# under 10,000 requests per day, to send a User-Agent, and to page through large
# result sets with `order_by=id&order=asc&id_above=<last id>` instead of `page`
# (which stops at 10,000 records). Everything here follows those rules.

# Session state: time of the last request and number of requests made
.fwsinat <- new.env(parent = emptyenv())
.fwsinat$last_request <- 0
.fwsinat$n_requests <- 0

# Fields asked for from API v2. v2 returns only these, which keeps each page of
# 200 observations to roughly 100 KB (API v1 returns every identification,
# photo and comment, often over 50 KB per observation).
inat_v2_fields <- paste0(
  "(id:!t,uuid:!t,observed_on:!t,updated_at:!t,quality_grade:!t,location:!t,",
  "obscured:!t,geoprivacy:!t,taxon_geoprivacy:!t,public_positional_accuracy:!t,",
  "captive:!t,license_code:!t,description:!t,user:(login:!t),",
  "taxon:(id:!t,name:!t,rank:!t,iconic_taxon_name:!t,preferred_common_name:!t))")

inat_per_page <- 200L

inat_base_url <- function() getOption("fwsinat.base_url", "https://api.inaturalist.org")

inat_user_agent <- function() {
  v <- tryCatch(as.character(utils::packageVersion("fwsinat")), error = function(e) "dev")
  paste0("fwsinat/", v, " (USFWS National Wildlife Refuge System; R)")
}

# Number of API requests made so far in this R session
inat_requests_made <- function() .fwsinat$n_requests

# Wait so requests start at least `fwsinat.delay` seconds apart (default 1)
inat_wait <- function() {
  delay <- getOption("fwsinat.delay", 1)
  elapsed <- as.numeric(Sys.time()) - .fwsinat$last_request
  if (elapsed < delay) Sys.sleep(delay - elapsed)
  .fwsinat$last_request <- as.numeric(Sys.time())
}

# GET a JSON endpoint, with throttling and retries.
#  - 429 (too many requests): waits (Retry-After header, or 60 s, 120 s, ...) and retries
#  - 5xx, timeouts, dropped connections: waits 10, 30, 90, 270 s and retries
#  - other 4xx (bad request, not found): stops right away; retrying won't help
inat_api_get <- function(path, query = list(), max_tries = 5) {
  url <- paste0(inat_base_url(), "/", path)
  query <- query[!vapply(query, is.null, logical(1))]
  # Write numbers in full (as.character(330000000) would give "3.3e+08")
  query <- lapply(query, function(v) {
    if (is.numeric(v)) format(v, scientific = FALSE, trim = TRUE) else as.character(v)
  })
  wait_mult <- getOption("fwsinat.retry_wait", 1)
  problem <- "unknown error"
  for (attempt in seq_len(max_tries)) {
    inat_wait()
    .fwsinat$n_requests <- .fwsinat$n_requests + 1
    resp <- tryCatch(
      httr::GET(url, query = query,
                httr::user_agent(inat_user_agent()),
                httr::timeout(getOption("fwsinat.timeout", 120))),
      error = function(e) e)

    status <- NA_integer_
    if (inherits(resp, "error")) {
      problem <- conditionMessage(resp)
    } else {
      status <- httr::status_code(resp)
      if (status == 200) {
        txt <- httr::content(resp, as = "text", encoding = "UTF-8")
        out <- tryCatch(jsonlite::fromJSON(txt, simplifyVector = FALSE),
                        error = function(e) NULL)
        if (!is.null(out)) return(out)
        problem <- "unreadable response"
      } else {
        problem <- paste("HTTP", status)
        if (status >= 400 && status < 500 && status != 429 && status != 408)
          stop("iNaturalist API request failed (", problem, "): ",
               inat_error_text(resp), "\n  ", resp$url, call. = FALSE)
      }
    }
    if (attempt == max_tries) break
    wait <- if (!is.na(status) && status == 429) {
      retry_after(resp, default = 60 * attempt)
    } else {
      10 * 3 ^ (attempt - 1)
    }
    wait <- wait * wait_mult
    message(sprintf("  %s on attempt %d of %d; retrying in %.0f s.",
                    problem, attempt, max_tries, wait))
    Sys.sleep(wait)
  }
  stop("iNaturalist API request failed after ", max_tries, " attempts (",
       problem, ").", call. = FALSE)
}

retry_after <- function(resp, default) {
  ra <- suppressWarnings(as.numeric(httr::headers(resp)[["retry-after"]]))
  if (length(ra) == 1 && !is.na(ra) && ra > 0) min(ra, 600) else default
}

inat_error_text <- function(resp) {
  txt <- tryCatch(httr::content(resp, as = "text", encoding = "UTF-8"),
                  error = function(e) "")
  err <- tryCatch(jsonlite::fromJSON(txt, simplifyVector = TRUE)$error,
                  error = function(e) NULL)
  if (is.null(err)) substr(txt, 1, 300) else paste(unlist(err), collapse = "; ")
}

# Query parameters for an observation search on one place.
# quality_grade = NULL means "verifiable" (research grade + needs ID), which is
# what the USFWS NWRS project collects.
inat_obs_query <- function(place_id, inat_proj = NULL, taxon_name = NULL, d1 = NULL,
                           d2 = NULL, since_date = NULL, quality_grade = NULL) {
  list(place_id = place_id,
       project_id = inat_proj,
       verifiable = if (is.null(quality_grade)) "true" else NULL,
       quality_grade = if (is.null(quality_grade)) NULL else paste(quality_grade, collapse = ","),
       taxon_name = taxon_name,
       d1 = d1,
       d2 = d2,
       updated_since = since_date)
}

# Numeric ID for a project slug (looked up once per session with API v1), so the
# project filter works the same on API v1 and v2
resolve_project_id <- function(inat_proj) {
  if (is.null(inat_proj)) return(NULL)
  if (grepl("^[0-9]+$", inat_proj)) return(inat_proj)
  if (is.null(.fwsinat$projects)) .fwsinat$projects <- list()
  if (is.null(.fwsinat$projects[[inat_proj]])) {
    res <- inat_api_get(paste0("v1/projects/", inat_proj))
    if (!length(res$results)) stop("iNaturalist project not found: ", inat_proj, call. = FALSE)
    .fwsinat$projects[[inat_proj]] <- as.character(res$results[[1]]$id)
  }
  .fwsinat$projects[[inat_proj]]
}

# Number of observations matching a query (one small API v1 request)
inat_count <- function(query) {
  res <- inat_api_get("v1/observations", c(query, list(per_page = 0)))
  as.numeric(res$total_results)
}

# Condition used to stop a run cleanly when the daily request budget runs out
budget_condition <- function(needed, allowed) {
  structure(
    class = c("fwsinat_budget", "error", "condition"),
    list(message = sprintf(paste("needs about %s requests but only %s are left in",
                                 "today's request budget"),
                           format(needed, big.mark = ","), format(allowed, big.mark = ",")),
         call = NULL, needed = needed, allowed = allowed))
}

# Retrieve every observation matching `query`, 200 at a time, paging by
# observation ID so there is no 10,000-record limit. Returns a data frame of raw
# fields (see parse_inat_obs) with attributes n_expected and n_requests.
inat_fetch_obs <- function(query, api = "v2", max_requests = Inf, verbose = TRUE) {
  path <- if (api == "v2") "v2/observations" else "v1/observations"
  pages <- list()
  last_id <- NULL
  expected <- NA_real_
  n <- 0
  requests <- 0

  repeat {
    q <- c(query, list(order_by = "id", order = "asc", per_page = inat_per_page,
                       id_above = last_id))
    if (api == "v2") q$fields <- inat_v2_fields
    res <- inat_api_get(path, q)
    requests <- requests + 1
    results <- res$results
    remaining <- suppressWarnings(as.numeric(res$total_results))  # matches with id > id_above
    if (length(remaining) != 1 || is.na(remaining)) remaining <- Inf

    if (is.na(expected)) {
      expected <- remaining
      # In case API v2 caps its total at 10,000, get the exact count from v1
      if (api == "v2" && expected >= 10000) {
        requests <- requests + 1
        expected <- tryCatch(max(expected, inat_count(query)), error = function(e) expected)
      }
      needed <- max(1, ceiling(expected / inat_per_page)) + (requests - 1)
      if (is.finite(needed) && needed > max_requests) stop(budget_condition(needed, max_requests))
      if (verbose && is.finite(expected) && expected > 2000)
        message("  ", format(expected, big.mark = ","), " observations; about ",
                ceiling(needed * max(getOption("fwsinat.delay", 1), 1.5) / 60),
                " minutes")
    }
    if (!length(results)) break

    pages[[length(pages) + 1]] <- parse_inat_obs(results)
    n <- n + length(results)
    new_last <- results[[length(results)]]$id
    if (!is.null(last_id) && identical(as.numeric(new_last), as.numeric(last_id))) break
    last_id <- new_last

    if (verbose && length(pages) %% 25 == 0)
      message("  ", format(n, big.mark = ","), " of ",
              format(expected, big.mark = ","), " retrieved")
    if (length(results) >= remaining) break       # this page held all that was left
    if (requests >= max_requests) stop(budget_condition(requests + 1, max_requests))
  }

  out <- if (length(pages)) as.data.frame(dplyr::bind_rows(pages)) else parse_inat_obs(list())
  attr(out, "n_expected") <- expected
  attr(out, "n_requests") <- requests
  out
}

# Pull one field from each observation (NULL / missing -> NA)
obs_field <- function(results, path, type) {
  na <- switch(type, character = NA_character_, numeric = NA_real_, logical = NA)
  vapply(results, function(o) {
    x <- o
    for (p in path) {
      if (!is.list(x) || is.null(x[[p]])) return(na)
      x <- x[[p]]
    }
    if (length(x) != 1) return(na)
    switch(type,
           character = as.character(x),
           numeric = suppressWarnings(as.numeric(x)),
           logical = as.logical(x))
  }, FUN.VALUE = na, USE.NAMES = FALSE)
}

# Turn a list of observations from API v1 or v2 into a flat data frame
parse_inat_obs <- function(results) {
  loc <- obs_field(results, "location", "character")
  loc[is.na(loc)] <- ""
  parts <- strsplit(loc, ",", fixed = TRUE)
  coord <- function(i) vapply(parts, function(p) {
    if (length(p) == 2) suppressWarnings(as.numeric(p[i])) else NA_real_
  }, numeric(1))
  data.frame(
    obs_id = as.integer(obs_field(results, "id", "numeric")),
    uuid = obs_field(results, "uuid", "character"),
    observed_on = obs_field(results, "observed_on", "character"),
    updated_at = obs_field(results, "updated_at", "character"),
    quality_grade = obs_field(results, "quality_grade", "character"),
    latitude = coord(1),
    longitude = coord(2),
    obscured = obs_field(results, "obscured", "logical"),
    geoprivacy = obs_field(results, "geoprivacy", "character"),
    taxon_geoprivacy = obs_field(results, "taxon_geoprivacy", "character"),
    public_positional_accuracy = obs_field(results, "public_positional_accuracy", "numeric"),
    captive = obs_field(results, "captive", "logical"),
    license_code = obs_field(results, "license_code", "character"),
    description = obs_field(results, "description", "character"),
    user_login = obs_field(results, c("user", "login"), "character"),
    taxon_id = as.integer(obs_field(results, c("taxon", "id"), "numeric")),
    taxon_name = obs_field(results, c("taxon", "name"), "character"),
    taxon_rank = obs_field(results, c("taxon", "rank"), "character"),
    iconic_taxon_name = obs_field(results, c("taxon", "iconic_taxon_name"), "character"),
    common_name = obs_field(results, c("taxon", "preferred_common_name"), "character"),
    stringsAsFactors = FALSE)
}
