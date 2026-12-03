#' \code{fwsinat} package
#'
#' Retrieve iNaturalist observations on USFWS National Wildlife Refuge System
#' properties. Start with \code{\link{inat_retrieve_all}} for every refuge, or
#' \code{\link{find_refuges}} and \code{\link{inat_retrieve}} for a few. See the README.
#'
#' Options (set with \code{options()}): \code{fwsinat.delay} seconds between requests
#' (default 1), \code{fwsinat.timeout} seconds per request (default 120).
#'
#' @name fwsinat
#' @aliases fwsinat-package
#' @import dplyr
#' @importFrom rlang .data
"_PACKAGE"

## quiets concerns of R CMD check re: the .'s that appear in pipelines
if(getRversion() >= "2.15.1")  utils::globalVariables(c("."))
