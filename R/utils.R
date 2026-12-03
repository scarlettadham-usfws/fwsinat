layman_iconic <- function(iconics) {
  case_when(
    iconics == "Plantae" ~ "Plants",
    iconics == "Animalia" ~ "Animals",
    iconics == "Mollusca" ~ "Mollusks",
    iconics == "Actinopterygii" ~ "Ray-finned Fishes",
    iconics == "Mammalia" ~ "Mammals",
    iconics == "Aves" ~ "Birds",
    iconics == "Reptilia" ~ "Reptiles",
    iconics == "Amphibia" ~ "Amphibians",
    iconics == "Arachnida" ~ "Arachnids",
    iconics == "Insecta" ~ "Insects",
    iconics == "Fungi" ~ "Fungi",
    iconics == "Protozoa" ~ "Protozoans",
    iconics == "Chromista" ~ "Chromists",
    TRUE ~ NA_character_
  )
}

clean_orgnames <- function(orgnames) {
  old <- c("NATIONAL WILDLIFE REFUGE", "NATIONAL WILDLIFE RANGE",
           "WATERFOWL PRODUCTION AREA", "WILDLIFE MANAGEMENT AREA",
           "NATIONAL FISH AND WILDLIFE REFUGE", "WILDLIFE REFUGE",
           "NATIONAL FISH HATCHERY", "FARM SERVICE AGENCY")
  new <- c("NWR", "NWR", "WPA", "WMA", "NFWR", "WR", "NFH", "FSA")
  for(i in seq_along(old))
    orgnames <- gsub(old[i], new[i], orgnames, fixed = TRUE)
  orgnames
}

clean_sci_name <- function(sn_string) {
  # Trim any leading/trailing blank spaces
  sn_string <- gsub("^\\s+|\\s+$", "", sn_string) %>%
    # Replace UTF-8 'hybrid' indicator with 'x'
    gsub("\u00D7|\u2715", "x", .) %>%
    # Drop any other improper characters
    iconv(., "UTF-8", "ascii", sub = "") %>%
    # Clean up any resulting double spaces...
    gsub("\\s+", " ", .)
  sn_string
}

# TRUE for NA or empty/blank strings
is_missing <- function(x) is.na(x) | !nzchar(trimws(x))

construct_fn <- function(x, ext = ".xlsx") {
  x %>% gsub(" ", "_", .) %>%
    gsub("\\.|,|;|'|/|\\\\|:|\\(|\\)|&", "", .) %>%
    paste0(ext)
}

as_fwsinat <- function(x) {
  if (inherits(x, "fwsinat")) return(x)
  class(x) <- c("fwsinat", class(x))
  return(x)
}

wrap_text <- function(...) {
  text <- list(...)
  text <- paste(text, collapse = " ")
  paste(strwrap(text), collapse = "\n")
}

fmt_n <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)

# Columns of an fwsinat object, in order
fwsinat_cols <- c("orgname", "sci_name", "com_name", "itis_com_name", "iconic_taxon",
                  "itis_taxon_rank", "date", "last_inat_update", "lat", "lon",
                  "loc_obscured", "notes", "grade", "url", "user",
                  "obs_id", "inat_place_id", "inat_sci_name", "taxon_id", "taxon_rank",
                  "coord_uncertainty_m", "geoprivacy", "taxon_geoprivacy", "captive",
                  "license")

# Raw API fields (parse_inat_obs) -> fwsinat columns for one property
format_obs <- function(raw, orgname, place_id) {
  n <- nrow(raw)
  com_name <- raw$common_name
  com_name[is_missing(com_name)] <- NA_character_
  notes <- raw$description
  notes[is_missing(notes)] <- NA_character_
  url <- if (n) paste0("https://www.inaturalist.org/observations/", raw$obs_id) else character()
  out <- data.frame(
    orgname = rep(orgname, n),
    sci_name = as.character(clean_sci_name(raw$taxon_name)),
    com_name = com_name,
    itis_com_name = rep(NA_character_, n),
    iconic_taxon = layman_iconic(raw$iconic_taxon_name),
    itis_taxon_rank = rep(NA_character_, n),
    date = as.Date(substr(raw$observed_on, 1, 10), format = "%Y-%m-%d"),
    last_inat_update = as.Date(substr(raw$updated_at, 1, 10), format = "%Y-%m-%d"),
    lat = raw$latitude,
    lon = raw$longitude,
    loc_obscured = raw$obscured,
    notes = notes,
    grade = raw$quality_grade,
    url = url,
    user = raw$user_login,
    obs_id = raw$obs_id,
    inat_place_id = rep(as.integer(place_id), n),
    inat_sci_name = raw$taxon_name,
    taxon_id = raw$taxon_id,
    taxon_rank = raw$taxon_rank,
    coord_uncertainty_m = raw$public_positional_accuracy,
    geoprivacy = raw$geoprivacy,
    taxon_geoprivacy = raw$taxon_geoprivacy,
    captive = raw$captive,
    license = raw$license_code,
    stringsAsFactors = FALSE)
  out <- out[!is.na(out$lat) & !is.na(out$lon), , drop = FALSE]
  out[order(out$iconic_taxon, out$sci_name, -as.numeric(out$date)), , drop = FALSE]
}

# Optional ITIS names (needs the itistools package)
add_itis <- function(obs) {
  if (!requireNamespace("itistools", quietly = TRUE))
    stop("`itis = TRUE` needs the itistools package:\n",
         "  remotes::install_github(\"adamdsmith/itistools\")", call. = FALSE)
  nms <- unique(obs$sci_name[!is.na(obs$sci_name)])
  if (!length(nms)) return(obs)
  itis <- as.data.frame(itistools::get_itis(nms), stringsAsFactors = FALSE)
  if (!nrow(itis) || !"valid_sci_name" %in% names(itis)) return(obs)
  itis <- itis[!duplicated(itis$sci_name), ]
  m <- match(obs$sci_name, itis$sci_name)
  obs$itis_com_name <- itis$itis_com_name[m]
  obs$itis_taxon_rank <- itis$itis_taxon_rank[m]
  valid <- itis$valid_sci_name[m]
  obs$sci_name <- ifelse(is.na(valid), obs$sci_name, valid)
  obs
}

# Write a file through a temporary name, then rename it into place. The rename
# is retried, then replaced by a copy, because synced folders (OneDrive) can
# briefly lock new files.
write_safely <- function(path, write_fun) {
  tmp <- paste0(path, ".partial")
  write_fun(tmp)
  for (i in 1:5) {
    if (file.exists(path)) unlink(path)
    if (suppressWarnings(file.rename(tmp, path))) return(invisible(path))
    Sys.sleep(i)
  }
  if (file.copy(tmp, path, overwrite = TRUE)) {
    unlink(tmp)
    return(invisible(path))
  }
  stop("Could not write ", path, call. = FALSE)
}

# CSV in UTF-8 with a byte-order mark, so Excel shows accented names correctly.
# Written as bytes, so the result is the same whatever the R session's locale;
# numbers are never written in e-notation.
write_csv_utf8 <- function(x, path, chunk = 50000) {
  x <- as.data.frame(x)
  csv_col <- function(v) {
    if (inherits(v, "Date")) {
      out <- format(v, "%Y-%m-%d")
    } else if (inherits(v, "POSIXt")) {
      out <- format(v, "%Y-%m-%d %H:%M:%S")
    } else if (is.logical(v) || is.integer(v)) {
      out <- as.character(v)
    } else if (is.numeric(v)) {
      out <- formatC(v, digits = 15, format = "fg", flag = "")
      out <- trimws(out)
    } else {
      v <- enc2utf8(as.character(v))
      out <- paste0("\"", gsub("\"", "\"\"", v, fixed = TRUE, useBytes = TRUE), "\"")
    }
    out[is.na(v)] <- ""
    out
  }
  write_safely(path, function(p) {
    con <- file(p, open = "wb")
    on.exit(close(con))
    writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), con)
    header <- paste0("\"", names(x), "\"", collapse = ",")
    writeLines(header, con, sep = "\r\n", useBytes = TRUE)
    if (nrow(x)) {
      for (s in seq(1, nrow(x), by = chunk)) {
        rows <- s:min(nrow(x), s + chunk - 1)
        cols <- lapply(x[rows, , drop = FALSE], csv_col)
        lines <- do.call(paste, c(unname(cols), sep = ","))
        writeLines(lines, con, sep = "\r\n", useBytes = TRUE)
      }
    }
  })
}

# Read a CSV written by write_csv_utf8 (UTF-8 with a byte-order mark)
read_csv_utf8 <- function(path, ...) {
  utils::read.csv(path, fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE, ...)
}

write_rds_safely <- function(x, path) write_safely(path, function(p) saveRDS(x, p))
