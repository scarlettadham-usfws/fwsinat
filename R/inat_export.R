#' Export iNaturalist observations to Excel file(s), one per USFWS property
#'
#' @param fwsinat \code{fwsinat} \code{data.frame} of iNaturalist observations
#'  produced by running \code{\link{inat_retrieve}}, \code{\link{inat_combine}} or
#'  \code{readRDS} on a file saved by \code{\link{inat_retrieve_all}}
#' @param dir a non-empty character scalar giving the directory within which to store
#'  exported spreadsheets
#' @param overwrite logical (default \code{TRUE}) indicating whether to overwrite an existing file
#' @param verbose logical (default \code{TRUE}) indicating whether to provide messaging during
#'  export process
#'
#' @return \code{NULL}; Exports Excel file(s) to \code{dir}
#'
#' @import openxlsx
#' @export
#' @examples
#' \dontrun{
#' fws <- inat_retrieve(find_refuges("dismal"), inat_proj = NULL)
#' inat_export(fws, "C:/temp/test_export")
#' }

inat_export <- function (fwsinat, dir = NULL, overwrite = TRUE, verbose = TRUE) {

  if (!inherits(fwsinat, "fwsinat")) stop("This function is intended for use ",
                                          "only with `fwsinat` objects. See `?inat_retrieve`.")

  if (is.null(dir)) stop("You must specify and output directory.\n",
                         "If it does not exist it will be created.")
  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE)

  orgs <- sort(unique(fwsinat$orgname))

  oldOpt <- options("openxlsx.dateFormat" = "yyyy-mm-dd")
  on.exit(options(oldOpt))

  # Display names for file names
  r <- attr(fwsinat, "places")
  if (is.null(r)) r <- place_table()
  nms <- r$name[match(orgs, r$orgname)]
  nms[is.na(nms)] <- orgs[is.na(nms)]

  fwsinat <- as.data.frame(fwsinat)
  fwsinat$lat <- round(fwsinat$lat, 4)
  fwsinat$lon <- round(fwsinat$lon, 4)

  widths <- c(orgname = 25, sci_name = 25, com_name = 25, itis_com_name = 25,
              iconic_taxon = 16, itis_taxon_rank = 16, date = 13, last_inat_update = 13,
              lat = 9, lon = 9, loc_obscured = 13, notes = 16, grade = 10, url = 16,
              user = 16)

  for (j in seq_along(orgs)) {
    org <- orgs[j]
    org_dat <- fwsinat[fwsinat$orgname == org, , drop = FALSE]
    # Identify iNaturalist hyperlink column
    class(org_dat$url) <- "hyperlink"
    wb <- createWorkbook()
    urls <- which(names(org_dat) == "url")
    addWorksheet(wb, "fwsinat Output")

    col_widths <- unname(ifelse(names(org_dat) %in% names(widths),
                                widths[names(org_dat)], 14))
    setColWidths(wb, 1, cols = seq_along(org_dat), widths = col_widths)
    freezePane(wb, 1, firstRow = TRUE)

    # Write and save it
    writeData(wb, 1, org_dat, withFilter = TRUE)
    # Change hyperlink display text
    writeData(wb, sheet = 1, x = rep("iNaturalist record", nrow(org_dat)),
              startRow = 2, startCol = urls)

    fn <- construct_fn(nms[j])
    if (verbose) cat("Processing", paste0(nms[j], "...  "))
    saveWorkbook(wb, file.path(dir, fn), overwrite = overwrite)
    if (verbose) cat("Export successful.\n")
  }

  invisible()

}
