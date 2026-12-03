#' Harvest observations outside the USFWS National Wildlife Refuge System
#' iNaturalist project for a given property
#'
#' Only for traditional iNaturalist projects. The USFWS National Wildlife Refuge
#' System project became a collection project, which picks up every verifiable
#' observation in its refuge places on its own, so this function stops with a message
#' if \code{inat_proj} is a collection or umbrella project. Unlike the other functions
#' in this package, this one writes to iNaturalist (it adds observations to a project).
#'
#' @param refuge character string or vector indicating USFWS properties
#'  on which to harvest observations not associated with the USFWS
#'  National Wildlife Refuge System project ("usfws-national-wildlife-refuge-system";
#'  \url{http://www.inaturalist.org/projects/usfws-national-wildlife-refuge-system}).
#'  It is strongly advised that this parameter result from running
#'  \code{\link{find_refuges}} to avoid potential mismatches.  See Examples. By
#'  default (\code{refuge = NULL}), all USFWS properties with boundaries
#'  in iNaturalist are processed sequentially.
#' @param inat_proj character scalar of an iNaturalist project to which observations
#'  will be added (harvested). This can be a character slug or group ID. Default is
#'  to harvest observations on the \code{refuge} properties to the the USFWS National
#'  Wildlife Refuge System project ("usfws-national-wildlife-refuge-system";
#'  \url{http://www.inaturalist.org/projects/usfws-national-wildlife-refuge-system}).
#' @param taxon_name character scalar. Retrieve only observations associated with
#'  \code{taxon_name}. This also retrieves descendant taxa. This can greatly reduce
#'  harvesting time, and may be most useful harvest to projects for specific taxa
#'  (e.g., harvesting only 'Apoidea' observations to a bee and wasp project). Note
#'  if \code{taxon_name} is ambiguous and matches multiple taxa, no observations may
#'  be retrieved.
#' @param user character scalar of iNaturalist username or associated e-mail address
#' @param pw character scalar of iNaturalist password
#' @param interactive if \code{TRUE}, the default, the user is prompted to proceed
#'  prior to completing the harvest.  Setting to \code{FALSE} proceeds with the
#'  harvest without prompting
#'
#' @return This function performs a series of POST operations to assign observations
#'  to the USFWS NWRS project via the iNaturalist API (\url{???}). As a side effect,
#'  it returns a \code{data.frame} of observations that failed to be assigned, if any.
#'
#' @export
#' @examples
#' \dontrun{
#' # Harvest to the default USFWS NWRS project
#' hn <- find_refuges("harris neck")
#' hn_harvest <- inat_harvest(hn, user = "YOUR_USER_NAME", pw = "YOUR_PASSWORD")
#'
#' # Occasionally observations cannot be harvested because the user restricts their observations.
#' # If this happens, you will receive a message indicating how many records could not be harvested.
#' # If some records cannot be harvested, you can explore the reasons for these failures by
#' # "tabling" the error message column of the object you just created.
#' # Note that this only makes sense if you get a message about records not harvested
#' table(hn_harvest$error_msg)
#'
#' # Harvest to the USFWS NWRS Bee and Wasp project
#' hn <- find_refuges("harris neck")
#' hn_harvest <- inat_harvest(hn, inat_proj = "usfws-national-wildlife-refuge-system-bees-wasps",
#'                            taxon_name = "Apoidea", user = "YOUR_USER_NAME", pw = "YOUR_PASSWORD")
#' }

inat_harvest <- function(refuge = NULL, inat_proj = "usfws-national-wildlife-refuge-system",
                         taxon_name = NULL, user = NULL, pw = NULL, interactive = TRUE) {

  reqs <- list(user, pw)
  if (any(sapply(reqs, function(i) is.null(i) | !is.character(i))))
    stop("You must supply an iNaturalist username and password.")

  # Check project input
  proj <- inat_api_get(paste0("v1/projects/", inat_proj))
  if (!length(proj$results)) stop("Problem identifying project information: ", inat_proj)
  proj_id <- proj$results[[1]]$id
  proj_type <- proj$results[[1]]$project_type
  if (!is.null(proj_type) && proj_type %in% c("collection", "umbrella"))
    stop("'", inat_proj, "' is a ", proj_type, " project. iNaturalist adds matching ",
         "observations to it automatically, so there is nothing to harvest.", call. = FALSE)

  # Check refuge input
  pl <- resolve_places(refuge)
  refuge <- pl$orgname

  out <- lapply(refuge, function(i) {
    ref_name <- pl$name[pl$orgname == i]
    place_id <- pl$inat_place_id[pl$orgname == i]

    # Check necessity of harvest before pulling observations
    proj_obs <- inat_count(inat_obs_query(place_id, proj_id, taxon_name))
    all_obs <- inat_count(inat_obs_query(place_id, NULL, taxon_name))

    if (all_obs > proj_obs) {
      proj_obs <- inat_retrieve(i, inat_proj = inat_proj, taxon_name = taxon_name, verbose = FALSE)
      proj_obs <- if (is.null(proj_obs)) integer() else proj_obs$obs_id

      add_obs <- inat_retrieve(i, inat_proj = NULL, taxon_name = taxon_name, verbose = FALSE)
      user_obs <- data.frame(obs_id = add_obs$obs_id, user = add_obs$user,
                             stringsAsFactors = FALSE)
      add_obs <- setdiff(add_obs$obs_id, proj_obs)

    } else add_obs <- integer(0)

    message(length(add_obs), ifelse(is.null(taxon_name), "", paste0(" ", taxon_name)),
            " observations available for harvest on ", ref_name, ".")
    if (length(add_obs)) {
      if (interactive) {
        message("Do you want to proceed?")
        utils::menu(c("Yes", "No")) -> resp
        if (resp != 1) return(invisible(NULL))
      }

      # Set up authentication
      app_id <- "75994a8a45886aa6019654e83fad5833e53b29a426b3a5d5fcd9d00dfd55bf7a"
      app_secret <- "3cf3144a278cfd6f2637f942a91dc78560a852f6c2043eb9bfdbd4c3d5d485f9"
      base_url <- "https://www.inaturalist.org"
      payload <- list(client_id = app_id,
                      client_secret = app_secret,
                      grant_type = "password",
                      username = user,
                      password = pw)
      try_POST <- function(...) {
        for (k in 1:3) {
          inat_wait()
          out <- tryCatch(httr::POST(..., httr::user_agent(inat_user_agent())),
                          error = function(e) e)
          if (!inherits(out, "error") && httr::status_code(out) < 500) return(out)
          Sys.sleep(10 * k)
        }
        if (inherits(out, "error")) stop(conditionMessage(out), call. = FALSE)
        out
      }
      p_token <- try_POST(paste0(base_url, "/oauth/token"),
                          body = payload)
      token <- httr::content(p_token)$access_token

      pb <- utils::txtProgressBar(min = 0, max = length(add_obs), style = 3)
      ref_out <- lapply(seq_along(add_obs), function(k) {
        obs_id <- add_obs[k]
        post <- paste0("project_observation[observation_id]=", obs_id,
                       "&project_observation[project_id]=", proj_id)
        harvest <- try_POST(paste0(base_url, "/project_observations.json?", post),
                              httr::add_headers(Authorization = paste("Bearer", token)))
        has_error <- httr::http_error(harvest)
        utils::setTxtProgressBar(pb, k)
        data.frame(orgname = i,
                   observation_id = obs_id,
                   http_error = has_error,
                   error_msg = ifelse(has_error,
                                      paste(unlist(httr::content(harvest)$error), collapse = "; "),
                                      NA_character_),
                   stringsAsFactors = FALSE)
      })
      close(pb)

      ref_out <- dplyr::bind_rows(ref_out)
      ref_out <- ref_out[ref_out$http_error, , drop = FALSE]
      merge(ref_out, user_obs, by.x = "observation_id", by.y = "obs_id",
            all.x = TRUE, sort = FALSE)

    } else NULL

  })

  out <- dplyr::bind_rows(out)

  if (nrow(out) > 0) {
    message("Failed to harvest ", nrow(out), " observations due to errors.")
    short <- grep("Didn't pass rules", out$error_msg)
    if (!identical(integer(0), short)) out[short, "error_msg"] <- "Didn't pass project rules"
  }
  out

}
