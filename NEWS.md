# ptcompeteR 0.1.0

First development release.

## Automatic runs for European cities

* `pc_run_city()` runs the whole analysis from a city name: `pc_find_city()` (Eurostat city and
  Functional Urban Area; OpenStreetMap + GHSL elsewhere), `pc_osm_download()` (Geofabrik extracts,
  clipped and merged with osmium when a region spans several), `pc_find_gtfs()` (Mobility Database;
  current feeds from the publishers, stale and duplicate entries dropped, national feeds added when the
  city's own feed is missing and clipped), `pc_pick_date()` (a typical working day all feeds run) and
  `pc_eurostat_jobs()` (city employment).

## Outputs

* Per residential cell: job-weighted PT/car ratio, LISA cluster, PT investment priority class
  (`pc_typology()`), jobs reachable by PT and car (`pc_accessibility()`).
* Per workplace block: residents reaching it by car, by PT and with PT comparable to the car
  (`pc_destinations()`).
* Per municipality: `pc_lau()` and `pc_unit_summary()`.
* Per city: `pc_city_summary()` and `pc_compare_cities()`.
* Drivers of the ratio: OLS, spatial error and spatial Durbin models (`pc_drivers()`).

## Figures and console

* `pc_map()` with a colour-blind-safe palette (`pc_palette()`, validated with all four classes on
  screen), a scale bar and a summary subtitle; `pc_plot_distance()` (PT/car ratio by trip length);
  `pc_plot_cities()` (cities compared on four indicators).
* Run results print as a short summary.

## Robustness

* Saved steps carry a key of their inputs and settings, so changing a setting recomputes only what
  depends on it; interrupted routing resumes only with the same inputs.
* Downloads are atomic: an interrupted download never leaves a truncated file in the cache.
* Rail feeds are kept with as few as two stations in the region; constant predictors are dropped
  from the models; very small regions skip the cluster analysis instead of failing.

## Method and speed

* Population from GHS-POP; jobs from OSM non-residential buildings and points of interest, with GHSL
  volume as fallback.
* Travel-time matrices instead of itineraries; PT time is the fastest trip leaving within 10 minutes
  of the departure time (as r5r itineraries define it); car times routed in reverse from destinations;
  destinations merged into 400 m blocks; every step and download cached.
* Validated against the published Poznań case study (`dev/compare_paper.R`, `dev/poznan_full.R`).
