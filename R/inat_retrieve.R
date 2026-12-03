#' Retrieve iNaturalist observations on USFWS properties
#'
#' Retrieves observations for one or more USFWS properties and returns them in one
#' data frame. There is no limit on the number of records: results are paged by
#' observation ID, 200 at a time, about one request per second. For every
#' refuge at once, use \code{\link{inat_retrieve_all}}, which saves each refuge
#' to disk as it goes and can pick up where it stopped.
#'
#' The observations can also be restricted to a single iNaturalist project,
#'  which is associated with a "slug", usually in the form of the project name
#'  as a single lower case string with words separated by hyphens. For instance,
#'  the "USFWS National Wildlife Refuge System" project has a slug of
#'  "usfws-national-wildlife-refuge-system" and resides at
#'  \url{https://www.inaturalist.org/projects/usfws-national-wildlife-refuge-system}
#'
#' @param refuge character scalar or vector indicating USFWS properties
#'  on which to retrieve iNaturalist observations.  It is strongly advised that
#'  the input for this parameter result from running \code{\link{find_refuges}} to
#'  avoid potential mismatches.  See examples. By default, all USFWS properties in
#'  the NWRS iNaturalist project (593 places) are used.
#' @param inat_proj character scalar of an iNaturalist project as an iNaturalist
#'  slug or project ID. Default is to retrieve records on the property that are
#'  in the USFWS National Wildlife Refuge System project
#'  ("usfws-national-wildlife-refuge-system"). Use \code{inat_proj = NULL} for all
#'  iNaturalist records on the property.
#' @param taxon_name character scalar. Retrieve only observations associated with
#'  \code{taxon_name}. This also retrieves descendant taxa. Note if \code{taxon_name} is
#'  ambiguous and matches multiple taxa, no observations may be retrieved.
#' @param d1 First date of a date range as string in the form yyyy-mm-dd (e.g. "2017-07-01").
#'  Specifying only \code{d1} returns all records on and after \code{d1}.
#' @param d2 Last date of a date range as string in the form yyyy-mm-dd (e.g. "2017-07-31").
#'  Specifying only \code{d2} returns all records on and before \code{d2}.
#' @param since_date string with a date or UTC date-time (e.g. "2017-07-04" or
#'  "2017-07-04T13:40:13"). Only records added or updated on iNaturalist after
#'  this time will be returned. Primarily intended for internal use from
#'  \code{\link{inat_update}}.
#' @param multipart logical (default \code{FALSE}). If \code{TRUE}, the current
#'  system time is recorded as the \code{query_dt} attribute of the resulting
#'  \code{fwsinat} object rather than \code{d2}, if specified. (No longer needed to get
#'  past 10,000 records; kept so older scripts still run.)
#' @param verbose logical (default \code{TRUE}); print informative messages? If not, a
#'  progress bar is shown.
#' @param quality_grade \code{NULL} (default) for verifiable observations (research
#'  grade and needs ID, the same set the NWRS project collects), or one or more of
#'  "research", "needs_id" and "casual".
#' @param itis logical (default \code{FALSE}). If \code{TRUE}, look up names in ITIS and
#'  fill \code{sci_name} (ITIS valid name), \code{itis_com_name} and \code{itis_taxon_rank}.
#'  Needs the itistools package (\code{remotes::install_github("adamdsmith/itistools")}).
#' @param places optional data frame of places to use instead of the package's
#'  place table, such as the output of \code{\link{inat_project_places}}; needs at least
#'  the columns \code{name} and \code{inat_place_id}.
#' @param api "v2" (default) or "v1". API v2 returns only the fields this package uses
#'  and is many times faster; "v1" is a fallback if v2 ever stops working.
#'
#' @return \code{fwsinat} object (a \code{data.frame} with a few additional
#'  attributes) of iNaturalist observations associated with the supplied \code{refuge}(s)
#'  and \code{inat_proj}, if any, or \code{NULL} if there are none. Columns:
#'  \code{orgname}, \code{sci_name}, \code{com_name}, \code{itis_com_name},
#'  \code{iconic_taxon}, \code{itis_taxon_rank}, \code{date}, \code{last_inat_update},
#'  \code{lat}, \code{lon}, \code{loc_obscured}, \code{notes}, \code{grade}, \code{url},
#'  \code{user}, \code{obs_id}, \code{inat_place_id}, \code{inat_sci_name},
#'  \code{taxon_id}, \code{taxon_rank}, \code{coord_uncertainty_m}, \code{geoprivacy},
#'  \code{taxon_geoprivacy}, \code{captive}, \code{license}.
#'
#' @seealso \code{\link{inat_retrieve_all}} for every refuge, saved as it goes
#' @seealso \code{\link{inat_update}} for updating a previous iNaturalist data retrieval
#' @seealso \code{\link{inat_export}} for exporting an iNaturalist data retrieval
#'
#' @export
#' @examples
#' \dontrun{
#' # All iNaturalist observations on two refuges
#' bon <- find_refuges(c("bon secour", "dismal"))
#' bs_all <- inat_retrieve(bon, inat_proj = NULL)
#'
#' # Only those in the USFWS NWRS project, for July 2017
#' bs_july17 <- inat_retrieve(bon, d1 = "2017-07-01", d2 = "2017-07-31")
#'
#' # Another project
#' bs <- inat_retrieve(find_refuges("bon secour"), "bon-secour-national-wildlife-refuge-bioblitz")
#' }

inat_retrieve <- function(refuge = NULL,
                          inat_proj = "usfws-national-wildlife-refuge-system",
                          taxon_name = NULL, d1 = NULL, d2 = NULL, since_date = NULL,
                          multipart = FALSE, verbose = TRUE, quality_grade = NULL,
                          itis = FALSE, places = NULL, api = c("v2", "v1")) {

  api <- match.arg(api)
  pl <- resolve_places(refuge, places)
  if (length(inat_proj) > 1) stop("Only a single iNaturalist project may be specified")

  q_dt <- Sys.time()
  if (!is.null(d2) && !multipart) q_dt <- min(q_dt, as.POSIXct(as.Date(d2)))

  proj_status <- if (is.null(inat_proj)) "across all iNaturalist projects"
                 else paste("within the", inat_proj, "project")
  proj_id <- resolve_project_id(inat_proj)
  if (!verbose) pb <- utils::txtProgressBar(min = 0, max = nrow(pl), style = 3)

  obs <- lapply(seq_len(nrow(pl)), function(i) {
    if (verbose)
      message(wrap_text("Retrieving", ifelse(is.null(taxon_name), "", taxon_name),
                        "observations on", pl$name[i], proj_status))
    query <- inat_obs_query(pl$inat_place_id[i], proj_id, taxon_name, d1, d2,
                            since_date, quality_grade)
    raw <- inat_fetch_obs(query, api = api, verbose = verbose)
    out <- format_obs(raw, pl$orgname[i], pl$inat_place_id[i])
    if (verbose) {
      dropped <- nrow(raw) - nrow(out)
      message("  ", fmt_n(nrow(out)), " records",
              if (dropped > 0) paste0(" (", dropped, " without coordinates dropped)"))
    }
    if (!verbose) utils::setTxtProgressBar(pb, i)
    out
  })
  if (!verbose) close(pb)

  obs <- dplyr::bind_rows(obs)
  if (!nrow(obs)) {
    if (verbose) message("Your search returned zero results.")
    return(NULL)
  }
  if (itis) obs <- add_itis(obs)
  obs <- obs[, fwsinat_cols]
  rownames(obs) <- NULL

  class(obs) <- c("fwsinat", class(obs))
  attr(obs, "inat_proj") <- ifelse(is.null(inat_proj), "all", inat_proj)
  attr(obs, "fws_props") <- pl$orgname
  attr(obs, "query_dt") <- q_dt
  attr(obs, "places") <- pl
  attr(obs, "quality_grade") <- quality_grade
  obs
}
