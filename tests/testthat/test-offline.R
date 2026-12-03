# Offline tests: no requests are made to iNaturalist.

# Same shape as an API v2 response (fields as requested by fwsinat); values are made up.
v2_json <- '{"total_results":3,"page":1,"per_page":200,"results":[
 {"uuid":"a1","id":330000001,"observed_on":"2014-06-16","updated_at":"2024-12-27T12:28:01-05:00",
  "quality_grade":"research","location":"48.300425,-95.982179","obscured":false,"geoprivacy":null,
  "taxon_geoprivacy":null,"public_positional_accuracy":22,"captive":false,"license_code":"cc-by-nc",
  "description":"Two, \\"maybe\\" three\\nnear the levee","user":{"id":1,"login":"observer_a"},
  "taxon":{"id":47602,"name":"Quercus \\u00d7 bebbiana","rank":"hybrid","iconic_taxon_name":"Plantae",
           "preferred_common_name":"Ma\\u02bbo"}},
 {"uuid":"a2","id":2652270,"observed_on":null,"updated_at":"2024-12-27T01:53:53-05:00",
  "quality_grade":"needs_id","location":"48.300211,-95.982168","obscured":true,"geoprivacy":"obscured",
  "taxon_geoprivacy":"obscured","public_positional_accuracy":28000,"captive":false,"license_code":null,
  "description":"","user":{"id":2,"login":"observer_b"},"taxon":null},
 {"uuid":"a3","id":2652280,"observed_on":"2014-06-20","updated_at":"2020-01-17T15:50:41-05:00",
  "quality_grade":"research","location":null,"obscured":false,"geoprivacy":null,"taxon_geoprivacy":null,
  "public_positional_accuracy":353,"captive":false,"license_code":"cc-by","description":"",
  "user":{"id":3,"login":"observer_c"},
  "taxon":{"id":58583,"name":"Limenitis arthemis","rank":"species","iconic_taxon_name":"Insecta",
           "preferred_common_name":"White Admiral"}}]}'

test_that("API results are parsed and formatted", {
  res <- jsonlite::fromJSON(v2_json, simplifyVector = FALSE)$results
  raw <- fwsinat:::parse_inat_obs(res)
  expect_equal(nrow(raw), 3)
  expect_identical(raw$obs_id, c(330000001L, 2652270L, 2652280L))
  expect_equal(raw$latitude[1], 48.300425)
  expect_true(is.na(raw$latitude[3]))
  expect_true(is.na(raw$taxon_name[2]))

  x <- fwsinat:::format_obs(raw, "AGASSIZ NATIONAL WILDLIFE REFUGE", 119142)
  expect_identical(names(x), fwsinat:::fwsinat_cols)
  expect_equal(nrow(x), 2)                       # record without coordinates dropped
  expect_true("Quercus x bebbiana" %in% x$sci_name)
  expect_true("Quercus × bebbiana" %in% x$inat_sci_name)
  expect_true(any(is.na(x$date)))
  expect_true(all(grepl("^https://www.inaturalist.org/observations/", x$url)))
})

test_that("empty results give an empty table with the right column types", {
  x <- fwsinat:::format_obs(fwsinat:::parse_inat_obs(list()), "X", 1)
  expect_equal(nrow(x), 0)
  expect_type(x$sci_name, "character")
  expect_s3_class(x$date, "Date")
  expect_type(x$obs_id, "integer")
})

test_that("CSV output is UTF-8 with a BOM and reads back unchanged", {
  res <- jsonlite::fromJSON(v2_json, simplifyVector = FALSE)$results
  x <- fwsinat:::format_obs(fwsinat:::parse_inat_obs(res), "AGASSIZ NATIONAL WILDLIFE REFUGE", 119142)
  f <- tempfile(fileext = ".csv")
  fwsinat:::write_csv_utf8(x, f)
  expect_identical(readBin(f, "raw", 3), as.raw(c(0xEF, 0xBB, 0xBF)))
  y <- fwsinat:::read_csv_utf8(f, na.strings = "")
  expect_equal(nrow(y), nrow(x))
  expect_identical(y$obs_id, x$obs_id)
  expect_identical(y$notes, x$notes)
  expect_false(any(grepl("e+", readLines(f), fixed = TRUE)))
})

test_that("place list matches the NWRS project", {
  expect_length(find_refuges(), 593)
  expect_length(find_refuges(ptype = "NFH"), 14)
  expect_identical(refuge_places("ash meadows")$inat_place_id, 56749L)
  expect_error(fwsinat:::resolve_places("NOT A REFUGE"), "Not available")
  pl <- fwsinat:::check_place_df(data.frame(name = " Test  Refuge ", inat_place_id = "12"))
  expect_identical(pl$orgname, "TEST  REFUGE")
  expect_identical(pl$inat_place_id, 12L)
})
