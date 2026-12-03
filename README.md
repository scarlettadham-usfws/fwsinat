# fwsinat

An R package that retrieves iNaturalist observations on U.S. Fish and Wildlife Service properties, for one refuge or for every property in the National Wildlife Refuge System. It can also export a spreadsheet per refuge for refuge staff.

The package only reads from iNaturalist. It writes files to the folder you choose and nothing else, and it writes nothing to any database. (The one exception is `inat_harvest()`, described under Notes.)

Version 0.2.0 (December 2026). See [NEWS.md](NEWS.md) for what changed from the 2017 version.

## USFWS disclaimer

This United States Fish & Wildlife Service (USFWS) code is provided on an "as is" basis and the user assumes responsibility for its use. USFWS has relinquished control of the information and no longer has responsibility to protect the integrity, confidentiality, or availability of the information. Any reference to specific commercial products, processes, or services by service mark, trademark, manufacturer, or otherwise, does not constitute or imply their endorsement, recommendation or favoring by USFWS. The USFWS seal and logo shall not be used in any manner to imply endorsement of any commercial product or activity by USFWS or the United States Government.

## Install

You need R. Rtools is not needed.

```r
install.packages("remotes")
remotes::install_github("scarlettadham-usfws/fwsinat")
library(fwsinat)
```

Or download the zip (on the GitHub page, Code > Download ZIP) and install that file:

```r
remotes::install_local("C:/Users/YOU/Downloads/fwsinat-master.zip")
```

If you get an SSL or certificate error, update the curl package first (`install.packages("curl")`). Recent versions use the Windows certificate store, which holds the DOI certificates. If the error stays, run `file.edit("~/.Renviron")`, add the line `CURL_SSL_BACKEND=schannel`, save, and restart R.

## Every refuge

```r
library(fwsinat)
inat_retrieve_all("C:/inat_refuges")
```

This gets every verifiable iNaturalist observation (research grade and needs ID) on the 593 properties in the [USFWS National Wildlife Refuge System iNaturalist project](https://www.inaturalist.org/projects/usfws-national-wildlife-refuge-system): refuges, wetland management districts, wildlife management areas, waterfowl production areas and conservation areas.

How long it takes: the project holds about 2.4 million observations (December 2026). That is roughly 12,800 requests to iNaturalist and 4 to 6 hours of running. iNaturalist asks for fewer than 10,000 requests per day, so the run stops after 9,500 requests and says so. Run the same line the next day to finish.

If the run stops for any other reason (network trouble, computer restarts), run the same line again. Refuges that are already saved are skipped.

Use a local folder such as `C:/inat_refuges`. A OneDrive folder can lock files while it syncs, and the output should not go inside this project's folder either.

What ends up in the folder:

| File | What it is |
|---|---|
| `refuges/` | one `.csv` and one `.rds` file per property, written as each one finishes |
| `run_log.csv` | one row per property: records, requests, status and any error |
| `all_refuges.csv`, `all_refuges.rds` | everything combined, written when all properties are done |
| `settings.rds` | the query settings, so a rerun can't mix in a different query |

The CSV files are UTF-8, so names with accents or the Hawaiian ʻokina open correctly in Excel. To combine a partial run, use `inat_combine("C:/inat_refuges")`.

Columns: `orgname`, `sci_name`, `com_name`, `itis_com_name`, `iconic_taxon`, `itis_taxon_rank`, `date`, `last_inat_update`, `lat`, `lon`, `loc_obscured`, `notes`, `grade`, `url`, `user`, `obs_id`, `inat_place_id`, `inat_sci_name`, `taxon_id`, `taxon_rank`, `coord_uncertainty_m`, `geoprivacy`, `taxon_geoprivacy`, `captive`, `license`. There is one row per observation per property, so an observation inside two overlapping properties appears twice.

Other options:

```r
# One region
inat_retrieve_all("C:/inat_r6", refuge = find_refuges(region = 6))

# Research grade only
inat_retrieve_all("C:/inat_refuges_rg", quality_grade = "research")

# Load the combined result in R
all_obs <- readRDS("C:/inat_refuges/all_refuges.rds")
```

## A few refuges

`find_refuges()` searches the refuge list (case-insensitive; partial matches and regular expressions work). `inat_retrieve()` gets the observations and returns them in R.

```r
refs <- find_refuges(c("merritt", "lox", "chass"))
refs
#> [1] "ARTHUR R. MARSHALL LOXAHATCHEE NATIONAL WILDLIFE REFUGE"
#> [2] "CHASSAHOWITZKA NATIONAL WILDLIFE REFUGE"
#> [3] "MERRITT ISLAND NATIONAL WILDLIFE REFUGE"

# All iNaturalist observations on these refuges
obs <- inat_retrieve(refs, inat_proj = NULL)

# Only observations in the NWRS project (the default for inat_retrieve)
obs_proj <- inat_retrieve(refs)
```

Some searches match more than one refuge: `find_refuges("hatchie")` returns Hatchie, Lower Hatchie and Tallahatchie NWRs, and `find_refuges("^hatchie")` returns only Hatchie NWR.

Other arguments of `inat_retrieve()`: `taxon_name` (a taxon and everything under it), `d1` and `d2` (a date range, "yyyy-mm-dd"), `quality_grade`, and `itis = TRUE` to add ITIS names (needs `remotes::install_github("adamdsmith/itistools")`).

## Updating later

Retrievals are snapshots. `inat_update()` gets only the observations added or changed since the last retrieval:

```r
obs <- inat_update(obs)

all_obs <- readRDS("C:/inat_refuges/all_refuges.rds")
all_obs <- inat_update(all_obs)
saveRDS(all_obs, "C:/inat_refuges/all_refuges_updated.rds")
```

Observations deleted on iNaturalist since the last retrieval are not removed by an update.

## Spreadsheets for refuge staff

`inat_export()` writes one Excel file per property, with a link to each iNaturalist record:

```r
inat_export(obs, dir = "C:/temp/inat_export")
```

## The refuge list

`refuge_places()` returns the full table: name, iNaturalist place ID, ORGNAME, region and property type. It holds the 593 places in the NWRS iNaturalist project as of December 2026, plus 14 Southeast national fish hatcheries (`find_refuges(ptype = "NFH")`). The table is `inst/extdata/fws_place_ids.csv`.

If the project's boundaries change later, `inat_project_places()` reads the project's current place list from iNaturalist, and you can use it in place of the built-in list:

```r
pl <- inat_project_places()
inat_retrieve_all("C:/inat_refuges_new", places = pl)
```

## Notes

- Obscured observations. iNaturalist hides the exact location of many threatened and endangered species, and of observations whose observers chose to hide them. Those observations show a random point in a box of about 0.2 by 0.2 degrees, and iNaturalist counts them as inside a refuge's place only when that whole box fits within the place's bounding rectangle. So most obscured observations are missing from small refuges. The ones that are included have `loc_obscured = TRUE` and a large `coord_uncertainty_m`, usually about 28,000 m.
- Requests are about one per second, 200 observations per request, as iNaturalist asks. The package sends a user agent that names it.
- `api = "v1"` switches to the older iNaturalist API v1 if API v2 ever stops working. It is much slower, because v1 returns every identification and photo for each observation.
- `inat_harvest()` adds observations to a traditional iNaturalist project, so it writes to iNaturalist. The NWRS project is a collection project that picks up observations in refuge places on its own, so harvesting does not apply to it and the function stops with a message.

## What's in this project

| Path | What it is |
|---|---|
| `R/` | the package code |
| `inst/extdata/fws_place_ids.csv` | the refuge place list |
| `inst/extdata/Guide_to_using_the_iNaturalist_NWRS_Project.pdf` | 2017 guide to the NWRS iNaturalist project |
| `man/` | help pages (`?inat_retrieve_all` and so on in R) |
| `tests/` | offline tests that make no requests to iNaturalist |
| `NEWS.md` | changes by version |

## Credits

Written by Adam Smith (USFWS) in 2017: https://github.com/adamdsmith/fwsinat. Version 0.2.0 updates it for the current iNaturalist API and the current refuge list.
