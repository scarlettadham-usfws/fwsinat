#' Update previous retrieval of observations from iNaturalist
#'
#' Uses the query timestamp associated with the \code{fwsinat}
#'  object to perform a new iNaturalist retrieval for the associated
#'  USFWS properties (and possibly project) and updates records that have
#'  changed and adds records created since the previous query.
#'
#' Observations deleted on iNaturalist since the previous query are not removed.
#'
#' @param fwsinat \code{fwsinat} \code{data.frame} of iNaturalist observations
#'  produced by running \code{\link{inat_retrieve}}, \code{\link{inat_retrieve_all}}
#'  or \code{\link{inat_combine}}
#' @param overlap_days number of days before the previous query time to look back
#'  (default 1), so edits made while the previous query ran are not missed
#' @param verbose logical (default \code{FALSE}); print a message for every property?
#'
#' @return \code{fwsinat} object of iNaturalist observations associated
#'  with one or more USFWS properties, and potentially an iNaturalist project.
#'
#' @seealso \code{\link{inat_retrieve}} for details on making the initial
#'  retrieval of iNaturalist observations
#'
#' @export
#' @examples
#' \dontrun{
#' fws <- inat_retrieve(find_refuges("dismal"), inat_proj = NULL)
#'
#' # Wait a while... days, months... for users to update and add new observations
#' fws <- inat_update(fws)
#'
#' # Or update a full run
#' all_obs <- readRDS("C:/inat_refuges/all_refuges.rds")
#' all_obs <- inat_update(all_obs)
#' }

inat_update <- function(fwsinat, overlap_days = 1, verbose = FALSE) {

  if (!inherits(fwsinat, "fwsinat"))
    stop("This function is intended for use only with `fwsinat` objects.")
  old_q_dt <- attr(fwsinat, "query_dt")
  since_date <- format(old_q_dt - overlap_days * 86400, "%Y-%m-%dT%H:%M:%S", tz = "UTC")
  inat_proj <- attr(fwsinat, "inat_proj")
  if (identical(inat_proj, "all")) inat_proj <- NULL
  refuge <- unique(attr(fwsinat, "fws_props"))
  places <- attr(fwsinat, "places")
  quality_grade <- attr(fwsinat, "quality_grade")
  fws_props <- attr(fwsinat, "fws_props")

  # Skip properties that are no longer in the place list (e.g. National Bison Range)
  avail <- if (is.null(places)) place_table()$orgname else places$orgname
  gone <- setdiff(refuge, avail)
  if (length(gone)) {
    message("Skipping properties no longer in the place list: ", paste(gone, collapse = "; "))
    refuge <- setdiff(refuge, gone)
  }
  if (!length(refuge)) stop("None of these properties can be updated.")

  # Objects made by fwsinat 0.1 have fewer columns
  missing_cols <- setdiff(fwsinat_cols, names(fwsinat))
  for (m in missing_cols) fwsinat[[m]] <- NA
  if (length(missing_cols)) {
    fwsinat$obs_id <- as.integer(sub(".*/observations/", "", fwsinat$url))
    fwsinat$url <- paste0("https://www.inaturalist.org/observations/", fwsinat$obs_id)
  }
  fwsinat <- fwsinat[, fwsinat_cols]

  q_dt <- Sys.time()
  message("Checking ", length(refuge), " USFWS properties for iNaturalist observation updates.")
  upd_dat <- inat_retrieve(refuge, inat_proj, since_date = since_date, verbose = verbose,
                           quality_grade = quality_grade, places = places)

  restore_attrs <- function(x) {
    class(x) <- unique(c("fwsinat", class(x)))
    attr(x, "inat_proj") <- ifelse(is.null(inat_proj), "all", inat_proj)
    attr(x, "fws_props") <- fws_props
    attr(x, "places") <- if (is.null(places)) attr(upd_dat, "places") else places
    attr(x, "quality_grade") <- quality_grade
    attr(x, "query_dt") <- q_dt
    x
  }
  if (is.null(upd_dat)) {
    message("No updates available.")
    return(restore_attrs(fwsinat))
  }

  # Identify and replace earlier versions of updated records
  key_old <- paste(fwsinat$orgname, fwsinat$obs_id)
  key_new <- paste(upd_dat$orgname, upd_dat$obs_id)
  old_recs <- match(key_new, key_old)
  upd_rows <- old_recs[!is.na(old_recs)]

  message("Updated ", length(upd_rows), " existing records.")
  fwsinat <- as.data.frame(fwsinat)
  upd_dat <- as.data.frame(upd_dat)
  if (length(upd_rows)) fwsinat[upd_rows, ] <- upd_dat[!is.na(old_recs), ]

  message("Added ", sum(is.na(old_recs)), " new records.")
  out <- rbind(fwsinat, upd_dat[is.na(old_recs), , drop = FALSE])
  out <- out[order(out$orgname, out$iconic_taxon, out$sci_name, -as.numeric(out$date)), ]
  rownames(out) <- NULL
  restore_attrs(out)
}
