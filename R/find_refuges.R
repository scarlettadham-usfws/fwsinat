#' Find refuges or properties available for query
#'
#' Searches the list of USFWS properties that have a boundary ("place") on
#' iNaturalist. The list is the place list of the USFWS National Wildlife Refuge
#' System iNaturalist project (593 places as of December 2026: refuges, wetland
#' management districts, wildlife management areas, waterfowl production areas
#' and conservation areas), plus 14 Southeast national fish hatcheries.
#'
#' @param refuge character string scalar or vector (i.e., multiple entries allowed and
#'  regular expressions allowed) with which to search and return valid refuge or hatchery
#'  identifiers for use with \code{\link{inat_retrieve}}. Default (\code{NULL}) returns all
#'  properties of the types in \code{ptype}. Case-insensitive search. Regular expressions
#'  allowed. See Examples.
#' @param ptype character string scalar or vector of types of USFWS properties to search.
#'  Default is every type in the NWRS project: "NWR" (National Wildlife Refuge), "WMD"
#'  (Wetland Management District), "WMA" (Wildlife Management Area), "WPA" (Waterfowl
#'  Production Area) and "CA" (Conservation Area). Add "NFH" (National Fish Hatchery;
#'  Southeast region only) to include hatcheries.
#' @param region integer vector indicating which USFWS Region to search; see
#'  \url{https://www.fws.gov/about/regions}; valid values range from 1 to 8
#'
#' @return \code{find_refuges} returns a character vector of the proper organizational
#'  name (ORGNAME) for USFWS properties meeting the search criteria.  This output can be
#'  passed directly as the \code{refuge} argument in \code{\link{inat_retrieve}} or
#'  \code{\link{inat_retrieve_all}}. \code{refuge_places} returns the matching rows of
#'  the place table as a data frame (columns \code{name}, \code{inat_place_id},
#'  \code{orgname}, \code{fws_region}, \code{prop_type}).
#'
#' @export
#' @examples
#' \dontrun{
#' # Get all properties in the NWRS iNaturalist project
#' all_props <- find_refuges()
#'
#' # Get all National Wildlife Refuges
#' all_refs <- find_refuges(ptype = "NWR")
#'
#' # Search for refuges using a partial name match
#' ml <- find_refuges("longleaf")
#'
#' # Search for refuges matching multiple strings
#' multi <- find_refuges(c("longleaf", "romain"))
#'
#' # Same search using regular expressions
#' multi <- find_refuges("longleaf|romain")
#'
#' # Return all Mountain-Prairie (region 6) properties
#' r6 <- find_refuges(region = 6)
#'
#' # The place table itself
#' places <- refuge_places()
#' }

find_refuges <- function(refuge = NULL,
                         ptype = c("NWR", "WMD", "WMA", "WPA", "CA"),
                         region = 1:8L) {
  refuge_places(refuge, ptype, region)$orgname
}

#' @rdname find_refuges
#' @export
refuge_places <- function(refuge = NULL,
                          ptype = c("NWR", "WMD", "WMA", "WPA", "CA"),
                          region = 1:8L) {

  types <- c("NWR", "WMD", "WMA", "WPA", "CA", "NFH")
  if (!all(ptype %in% types))
    stop("Unknown property type (`ptype`). Options: ", paste(types, collapse = ", "))
  if (!all(region %in% 1:8L)) stop("Valid USFWS regions range from 1 to 8.")

  r <- place_table()
  r <- r[r$fws_region %in% region & r$prop_type %in% ptype, ]

  if (!is.null(refuge)) {
    hits <- unique(unlist(lapply(refuge, function(r_i) {
      which(grepl(r_i, r$orgname, ignore.case = TRUE))
    })))
    if (!length(hits)) stop("No properties matched your search criteria.")
    r <- r[sort(hits), ]
  }
  r <- r[order(r$orgname), ]
  rownames(r) <- NULL
  r
}

#' Current place list of an iNaturalist collection project
#'
#' Reads the place rules of an iNaturalist collection project (by default the
#' USFWS National Wildlife Refuge System project) so a retrieval can use the
#' project's current refuge boundaries. Places already in the package's place
#' table keep their names, regions and types; any place added to the project later
#' is looked up on iNaturalist and gets \code{fws_region = NA}.
#'
#' @param project iNaturalist project slug or ID
#'
#' @return data frame with the same columns as \code{\link{refuge_places}}, which can
#'  be passed as the \code{places} argument of \code{\link{inat_retrieve}} or
#'  \code{\link{inat_retrieve_all}}
#' @export
#' @examples
#' \dontrun{
#' pl <- inat_project_places()
#' inat_retrieve_all("C:/inat_refuges", places = pl)
#' }
inat_project_places <- function(project = "usfws-national-wildlife-refuge-system") {
  res <- inat_api_get(paste0("v1/projects/", project))
  if (!length(res$results)) stop("Project not found: ", project)
  p <- res$results[[1]]
  rules <- p$project_observation_rules
  ids <- unlist(lapply(rules, function(x) {
    if (identical(x$operand_type, "Place") && identical(x$operator, "observed_in_place?"))
      x$operand_id
  }))
  if (!length(ids))
    stop("Project ", project, " has no place rules; use refuge_places() instead.")
  ids <- unique(as.integer(ids))

  known <- place_table()
  out <- known[known$inat_place_id %in% ids, ]
  new_ids <- setdiff(ids, known$inat_place_id)
  if (length(new_ids)) {
    message(length(new_ids), " project place(s) are not in the package list; ",
            "looking up their names.")
    batches <- split(new_ids, ceiling(seq_along(new_ids) / 25))
    new <- do.call(rbind, lapply(batches, function(b) {
      pr <- inat_api_get(paste0("v1/places/", paste(b, collapse = ",")))
      do.call(rbind, lapply(pr$results, function(x) {
        nm <- gsub("\\s+", " ", trimws(x$name))
        data.frame(name = nm, inat_place_id = as.integer(x$id), orgname = toupper(nm),
                   fws_region = NA_integer_, prop_type = guess_ptype(nm),
                   stringsAsFactors = FALSE)
      }))
    }))
    out <- rbind(out, new)
  }
  gone <- setdiff(known$inat_place_id[known$prop_type != "NFH"], ids)
  if (length(gone))
    message(length(gone), " place(s) in the package list are no longer in the project.")
  out <- out[order(out$orgname), ]
  rownames(out) <- NULL
  out
}

# The bundled place table (inst/extdata/fws_place_ids.csv)
place_table <- function() {
  if (is.null(.fwsinat$places)) {
    f <- system.file("extdata", "fws_place_ids.csv", package = "fwsinat")
    r <- utils::read.csv(f, stringsAsFactors = FALSE, encoding = "UTF-8")
    r$inat_place_id <- as.integer(r$inat_place_id)
    r$fws_region <- as.integer(r$fws_region)
    .fwsinat$places <- r
  }
  .fwsinat$places
}

guess_ptype <- function(name) {
  n <- tolower(name)
  ifelse(grepl("conservation area", n), "CA",
  ifelse(grepl("wetland management district", n), "WMD",
  ifelse(grepl("wildlife management area", n), "WMA",
  ifelse(grepl("waterfowl production area", n), "WPA",
  ifelse(grepl("fish hatchery", n), "NFH", "NWR")))))
}

# Check a user-supplied place table and fill in optional columns
check_place_df <- function(places) {
  if (!is.data.frame(places) || !all(c("name", "inat_place_id") %in% names(places)))
    stop("`places` must be a data frame with at least the columns `name` and ",
         "`inat_place_id` (see refuge_places()).")
  places <- as.data.frame(places, stringsAsFactors = FALSE)
  places$name <- trimws(places$name)
  places$inat_place_id <- as.integer(places$inat_place_id)
  if (is.null(places$orgname)) places$orgname <- toupper(places$name)
  if (is.null(places$fws_region)) places$fws_region <- NA_integer_
  if (is.null(places$prop_type)) places$prop_type <- guess_ptype(places$name)
  places <- places[, c("name", "inat_place_id", "orgname", "fws_region", "prop_type")]
  if (anyNA(places$inat_place_id)) stop("`places` has missing or invalid inat_place_id values.")
  if (anyDuplicated(places$orgname)) stop("`places` has duplicate names: ",
                                         paste(unique(places$orgname[duplicated(places$orgname)]),
                                               collapse = "; "))
  places
}

# Place rows to retrieve, from `refuge` (orgnames) and/or a `places` table
resolve_places <- function(refuge = NULL, places = NULL) {
  tbl <- if (is.null(places)) refuge_places(ptype = c("NWR", "WMD", "WMA", "WPA", "CA", "NFH"))
         else check_place_df(places)
  if (is.null(refuge)) {
    if (is.null(places)) tbl <- tbl[tbl$prop_type != "NFH", ]
    return(tbl)
  }
  if (!is.character(refuge))
    stop("Function is expecting an input string of valid refuge names. See `?find_refuges`.")
  refuge <- unique(refuge)
  bad <- setdiff(refuge, tbl$orgname)
  if (length(bad))
    stop("Not available for retrieval (see `?find_refuges`): ", paste(bad, collapse = "; "))
  tbl[match(refuge, tbl$orgname), ]
}
