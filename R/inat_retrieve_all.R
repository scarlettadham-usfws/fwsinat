#' Retrieve iNaturalist observations for every refuge, saving as it goes
#'
#' Loops over every USFWS property (or the ones you pick), retrieves its
#' iNaturalist observations and saves each property to its own file as soon as it
#' finishes. If the run stops (network trouble, computer restarts, daily request
#' budget used up), run the same command again: properties that are already saved
#' are skipped. When every property is done, the results are combined into
#' \code{all_refuges.csv} and \code{all_refuges.rds}.
#'
#' The function only reads from iNaturalist. Nothing is written anywhere except
#' files in \code{out_dir}.
#'
#' @section How long it takes:
#' The NWRS project holds about 2.4 million verifiable observations (December 2026).
#' At 200 observations per request and about one request per second, that is roughly
#' 12,500 requests and 4 to 6 hours of running. iNaturalist asks for no more than
#' 10,000 requests per day, so with the default \code{max_requests} the full run
#' stops after about 9,500 requests and finishes when you run it again the next day.
#'
#' @section Files written to out_dir:
#' \describe{
#'  \item{refuges/}{one \code{.csv} and one \code{.rds} file per property}
#'  \item{run_log.csv}{one row per property attempt: records, requests, status, errors}
#'  \item{settings.rds}{the query settings, so a rerun can't mix different queries}
#'  \item{all_refuges.csv, all_refuges.rds}{everything combined (written when all
#'   properties are done, or by \code{\link{inat_combine}})}
#' }
#'
#' @param out_dir folder for the output files; created if needed. A local folder
#'  (for example \code{"C:/inat_refuges"}) is better than a OneDrive folder, which can
#'  lock files while they sync.
#' @param refuge optional character vector of property names from
#'  \code{\link{find_refuges}}. Default is every property in the NWRS project.
#' @param places optional place table to use instead of the package's, such as
#'  \code{\link{inat_project_places}()}.
#' @param inat_proj iNaturalist project slug or ID. Default \code{NULL} returns all
#'  iNaturalist observations on each property. (For the NWRS project this gives the same
#'  observations, because the project collects every verifiable observation in these
#'  places.)
#' @param quality_grade \code{NULL} (default) for verifiable observations (research grade
#'  and needs ID), or one or more of "research", "needs_id" and "casual".
#' @param taxon_name,d1,d2 optional filters, as in \code{\link{inat_retrieve}}
#' @param max_requests maximum API requests per calendar day for this output folder
#'  (default 9,500; iNaturalist asks for fewer than 10,000 a day). Requests logged in
#'  \code{run_log.csv} earlier the same day count against it. Use \code{Inf} for no limit.
#' @param overwrite logical (default \code{FALSE}). If \code{TRUE}, properties already
#'  saved in \code{out_dir} are retrieved again.
#' @param api "v2" (default) or "v1"; see \code{\link{inat_retrieve}}
#' @param verbose logical (default \code{TRUE}); print progress for each property?
#'
#' @return The run log (a data frame), invisibly. The observations are in the files.
#'  Load the combined set with \code{readRDS(file.path(out_dir, "all_refuges.rds"))}.
#'
#' @seealso \code{\link{inat_combine}}, \code{\link{inat_update}}, \code{\link{inat_export}}
#' @export
#' @examples
#' \dontrun{
#' # Every refuge, all iNaturalist observations (research grade + needs ID)
#' inat_retrieve_all("C:/inat_refuges")
#'
#' # Run the same line again to continue after a stop
#' inat_retrieve_all("C:/inat_refuges")
#'
#' # One region only
#' inat_retrieve_all("C:/inat_r6", refuge = find_refuges(region = 6))
#'
#' # Load the combined result
#' all_obs <- readRDS("C:/inat_refuges/all_refuges.rds")
#' }
inat_retrieve_all <- function(out_dir, refuge = NULL, places = NULL, inat_proj = NULL,
                              quality_grade = NULL, taxon_name = NULL, d1 = NULL,
                              d2 = NULL, max_requests = 9500, overwrite = FALSE,
                              api = c("v2", "v1"), verbose = TRUE) {

  api <- match.arg(api)
  if (missing(out_dir) || !is.character(out_dir) || length(out_dir) != 1)
    stop("Give an output folder, e.g. inat_retrieve_all(\"C:/inat_refuges\")")
  pl <- resolve_places(refuge, places)
  ref_dir <- file.path(out_dir, "refuges")
  dir.create(ref_dir, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(ref_dir)) stop("Could not create ", ref_dir)

  # Keep one query per folder, so results from different queries don't get mixed
  settings <- list(inat_proj = inat_proj, quality_grade = quality_grade,
                   taxon_name = taxon_name, d1 = d1, d2 = d2)
  settings_file <- file.path(out_dir, "settings.rds")
  if (file.exists(settings_file) && !overwrite) {
    old <- readRDS(settings_file)
    if (!identical(old, settings))
      stop("This folder holds results from a different query (project, quality grade,\n",
           "taxon or dates). Use a new out_dir, or overwrite = TRUE to start over.")
  }
  write_rds_safely(settings, settings_file)

  log_file <- file.path(out_dir, "run_log.csv")
  run_log <- read_run_log(log_file)
  today <- format(Sys.Date())
  used_today <- sum(run_log$requests[substr(run_log$finished, 1, 10) == today], na.rm = TRUE)
  budget <- max_requests - used_today

  pl$file <- file.path(ref_dir, construct_fn(paste(pl$name, pl$inat_place_id), ext = ""))
  done <- file.exists(paste0(pl$file, ".rds"))
  todo <- if (overwrite) seq_len(nrow(pl)) else which(!done)

  message("fwsinat: ", nrow(pl), " properties; ", sum(done), " already saved; ",
          length(todo), " to retrieve.")
  if (length(todo) && is.null(refuge) && is.null(places) && is.null(inat_proj) &&
      is.null(quality_grade) && is.null(taxon_name) && is.null(d1) && is.null(d2) &&
      sum(done) == 0) {
    est <- tryCatch(inat_count(list(project_id = "usfws-national-wildlife-refuge-system",
                                    verifiable = "true")), error = function(e) NA)
    if (!is.na(est)) {
      req <- ceiling(est / inat_per_page) + nrow(pl)
      message("About ", fmt_n(est), " observations: roughly ", fmt_n(req),
              " requests and ", round(req * 1.5 / 3600, 1), " hours of running",
              if (is.finite(max_requests) && req > max_requests)
                paste0(", spread over ", ceiling(req / max_requests),
                       " days because of the daily request limit"), ".")
    }
  }
  if (used_today > 0)
    message(fmt_n(used_today), " requests already used today; ",
            fmt_n(max(budget, 0)), " left.")

  proj_id <- if (length(todo)) resolve_project_id(inat_proj) else NULL
  stopped_for_budget <- FALSE
  n_errors_in_row <- 0
  for (k in seq_along(todo)) {
    i <- todo[k]
    if (budget <= 0) { stopped_for_budget <- TRUE; break }
    if (verbose) message("[", k, "/", length(todo), "] ", pl$name[i])
    started <- Sys.time()
    n0 <- inat_requests_made()
    query <- inat_obs_query(pl$inat_place_id[i], proj_id, taxon_name, d1, d2,
                            NULL, quality_grade)
    res <- tryCatch(inat_fetch_obs(query, api = api, max_requests = budget,
                                   verbose = verbose),
                    fwsinat_budget = function(e) e,
                    error = function(e) e)
    used <- inat_requests_made() - n0
    budget <- budget - used
    entry <- data.frame(orgname = pl$orgname[i], inat_place_id = pl$inat_place_id[i],
                        expected = NA_real_, records = NA_real_, requests = used,
                        status = NA_character_, error = NA_character_,
                        started = format(started, "%Y-%m-%d %H:%M:%S"),
                        finished = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
                        stringsAsFactors = FALSE)

    if (inherits(res, "fwsinat_budget")) {
      entry$status <- "not started: daily request budget"
      entry$error <- conditionMessage(res)
      run_log <- rbind(run_log, entry)
      write_csv_utf8(run_log, log_file)
      stopped_for_budget <- TRUE
      break
    }
    if (inherits(res, "error")) {
      entry$status <- "error"
      entry$error <- conditionMessage(res)
      run_log <- rbind(run_log, entry)
      write_csv_utf8(run_log, log_file)
      message("  ERROR: ", conditionMessage(res))
      n_errors_in_row <- n_errors_in_row + 1
      if (n_errors_in_row >= 3) {
        message("Stopping: 3 properties in a row failed. Check the connection, then ",
                "run the same command again to continue.")
        break
      }
      next
    }
    n_errors_in_row <- 0

    obs <- format_obs(res, pl$orgname[i], pl$inat_place_id[i])
    obs <- obs[, fwsinat_cols]
    rownames(obs) <- NULL
    class(obs) <- c("fwsinat", class(obs))
    attr(obs, "inat_proj") <- ifelse(is.null(inat_proj), "all", inat_proj)
    attr(obs, "fws_props") <- pl$orgname[i]
    attr(obs, "query_dt") <- started
    attr(obs, "places") <- pl[i, c("name", "inat_place_id", "orgname", "fws_region", "prop_type")]
    attr(obs, "quality_grade") <- quality_grade

    write_csv_utf8(obs, paste0(pl$file[i], ".csv"))
    write_rds_safely(obs, paste0(pl$file[i], ".rds"))

    entry$expected <- attr(res, "n_expected")
    entry$records <- nrow(obs)
    entry$status <- "done"
    run_log <- rbind(run_log, entry)
    write_csv_utf8(run_log, log_file)
    if (verbose) message("  saved ", fmt_n(nrow(obs)), " records (", used, " requests)")
  }

  done <- file.exists(paste0(pl$file, ".rds"))
  message("\n", sum(done), " of ", nrow(pl), " properties saved in ", ref_dir)
  if (stopped_for_budget)
    message("Stopped at the daily request limit (max_requests = ", fmt_n(max_requests),
            "). Run the same command tomorrow to continue.")
  if (all(done)) {
    if (length(todo) || !file.exists(file.path(out_dir, "all_refuges.rds"))) {
      message("All properties done; writing all_refuges.csv and all_refuges.rds")
      inat_combine(out_dir, verbose = FALSE)
    } else {
      message("All properties done; all_refuges.csv and all_refuges.rds are up to date.")
    }
  } else if (!stopped_for_budget) {
    message("Some properties are not saved yet (see run_log.csv). ",
            "Run the same command again to retry them.")
  }
  invisible(run_log)
}

#' Combine saved refuge files into one data set
#'
#' Reads every refuge file saved by \code{\link{inat_retrieve_all}} in \code{out_dir}
#' and combines them. \code{inat_retrieve_all} calls this itself when all properties
#' are done; call it directly to combine a partial run.
#'
#' @param out_dir the folder used with \code{\link{inat_retrieve_all}}
#' @param write logical (default \code{TRUE}); write \code{all_refuges.csv} and
#'  \code{all_refuges.rds} to \code{out_dir}?
#' @param verbose logical (default \code{TRUE}); print a summary?
#'
#' @return \code{fwsinat} object with every saved observation (one row per observation
#'  per property)
#' @export
inat_combine <- function(out_dir, write = TRUE, verbose = TRUE) {
  files <- list.files(file.path(out_dir, "refuges"), pattern = "\\.rds$", full.names = TRUE)
  if (!length(files)) stop("No saved refuge files in ", file.path(out_dir, "refuges"))
  parts <- lapply(files, readRDS)
  obs <- dplyr::bind_rows(lapply(parts, as.data.frame))
  obs <- obs[, fwsinat_cols]
  ord <- order(obs$orgname, obs$iconic_taxon, obs$sci_name, -as.numeric(obs$date))
  obs <- obs[ord, , drop = FALSE]
  rownames(obs) <- NULL

  class(obs) <- c("fwsinat", class(obs))
  attr(obs, "inat_proj") <- attr(parts[[1]], "inat_proj")
  attr(obs, "fws_props") <- unlist(lapply(parts, attr, "fws_props"))
  attr(obs, "query_dt") <- min(do.call(c, lapply(parts, attr, "query_dt")))
  attr(obs, "places") <- do.call(rbind, lapply(parts, attr, "places"))
  attr(obs, "quality_grade") <- attr(parts[[1]], "quality_grade")

  if (write) {
    write_rds_safely(obs, file.path(out_dir, "all_refuges.rds"))
    write_csv_utf8(obs, file.path(out_dir, "all_refuges.csv"))
  }
  if (verbose)
    message(fmt_n(nrow(obs)), " records from ", length(files), " properties",
            if (write) paste0("; written to ", file.path(out_dir, "all_refuges.csv")))
  obs
}

read_run_log <- function(log_file) {
  empty <- data.frame(orgname = character(), inat_place_id = integer(), expected = numeric(),
                      records = numeric(), requests = numeric(), status = character(),
                      error = character(), started = character(), finished = character(),
                      stringsAsFactors = FALSE)
  if (!file.exists(log_file)) return(empty)
  x <- read_csv_utf8(log_file, colClasses = "character")
  if (!all(names(empty) %in% names(x))) {
    warning("Could not read ", log_file, "; starting a new log.", call. = FALSE)
    return(empty)
  }
  x <- x[, names(empty)]
  x$inat_place_id <- as.integer(x$inat_place_id)
  for (k in c("expected", "records", "requests"))
    x[[k]] <- suppressWarnings(as.numeric(x[[k]]))
  x
}
