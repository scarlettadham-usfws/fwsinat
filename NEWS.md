# fwsinat 0.2.0 (2026-12-03)

## Retrieval

* Uses iNaturalist API v2 (`api.inaturalist.org/v2/observations`), asking only for the
  fields the package uses. The deprecated `www.inaturalist.org/observations.csv`
  endpoint is no longer used. `api = "v1"` is available as a fallback.
* Results are paged by observation ID (`order_by=id`, `id_above`), so there is no
  10,000-record limit and no prompt during a run.
* Requests are spaced at least 1 second apart, send a `fwsinat` user agent, and are
  retried after 429 (too many requests), 5xx errors and dropped connections.
* New `inat_retrieve_all()`: every property in one run, saved per property as it goes,
  resumable, with a run log and a daily request limit (default 9,500).
* New `inat_combine()` to combine saved property files.
* New `quality_grade` argument (default: verifiable, i.e. research grade + needs ID).
* `inat_update()` now sends `updated_since` in UTC with a one-day overlap, matches
  records by observation ID, and accepts objects made by version 0.1.

## Output

* New columns: `obs_id`, `inat_place_id`, `inat_sci_name`, `taxon_id`, `taxon_rank`,
  `coord_uncertainty_m`, `geoprivacy`, `taxon_geoprivacy`, `captive`, `license`.
  The 15 original columns keep their names and order.
* Observation URLs use https.

## Refuge list

* `inst/extdata/fws_place_ids.csv` now matches the 593 place rules of the USFWS National
  Wildlife Refuge System iNaturalist project (collection project 11904):
  * 37 places added (24 North Dakota and Montana easement refuges, Nine-Pipe and Pablo
    NWRs, Quillayute Needles and Three Arch Rocks NWRs, 7 conservation areas, the Alaska
    Maritime NWR visitor center and headquarters, and Ash Meadows NWR's current place 56749).
  * Removed: Ash Meadows NWR's old place 119161 and the National Bison Range
    (transferred to the Confederated Salish and Kootenai Tribes in 2022).
  * New property type "CA" (conservation area).
  * The 14 Southeast national fish hatcheries are kept (`find_refuges(ptype = "NFH")`).
* `find_refuges()` no longer includes hatcheries by default.
* New `refuge_places()` returns the place table; new `inat_project_places()` reads a
  collection project's current place list from iNaturalist.

## Dependencies

* itistools is optional (`itis = TRUE`); ITIS lookups are off by default.
* pbapply is no longer used, and packages are no longer installed automatically.
* `inat_harvest()` stops with a message for collection and umbrella projects.
* Removed the Travis CI configuration.
