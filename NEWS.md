# ptcompeteR 0.1.2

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
* Where more frequent service helps most: geographically weighted regression of the ratio
  (`pc_gwr()`, run by `pc_run()` when GWmodel is installed) and its map (`pc_map_gwr()`). Bandwidth by
  AICc from 25 % of the origins upwards; reproduces the reference study's local coefficients on its data.

## Study areas

* Functional Urban Areas shared by several cities are cut to the chosen city's side: municipalities
  drawn more strongly to another city (residents / distance squared) are left out
  (`pc_find_city(shared_fua = "split")`, the default; `"whole"` keeps the published FUA).
* Islands and exclaves more than 5 km from the rest of the city or region are dropped.
* Cache keys include the size of the region and core, not only their extent.
* Boundaries are cleaned of the near-duplicate vertices that unions leave, which made split regions
  (Bytom, Sintra) invalid on the sphere.
* Timetables: an outdated feed no longer hides a missing city network; national feeds are added when the
  current feeds leave the core city nearly empty (this restored Leipzig's buses and trams).

## Figures and console

* `pc_map()` with a colour-blind-safe palette (`pc_palette()`, validated with all four classes on
  screen), a scale bar and a summary subtitle; `pc_plot_distance()` (PT/car ratio by trip length);
  `pc_plot_cities()` (cities compared on four indicators).
* Run results print as a short summary.
* The console reports each stage with its time, a progress bar with the time left for the PT routing,
  and the total run time.

## Cache and example data

* Downloads go to one cache shared by all cities, `pc_cache_dir()`, and results to a folder per city
  in `pc_runs_dir()` (standard user folders from `tools::R_user_dir()`; options
  `ptcompeteR.cache_dir` and `ptcompeteR.runs_dir`). `pc_cache_info()` shows the size of each part and
  `pc_cache_clear()` frees it, deleting only the known parts of a ptcompeteR cache.
* `livorno`: a complete automatic run for Livorno, so that every step after the routing, the
  examples and the vignette run without Java or downloads.
* Every exported function has an example.

## Car congestion measured with TomTom

* With a TomTom API key (`options(ptcompeteR.tomtom_key = )` or `TOMTOM_API_KEY`; `pc_tomtom_key()`),
  `pc_run_city()` measures the city's own peak factors (`pc_congestion_tomtom()`): 300 home–work pairs
  by distance band, TomTom time at the routing hour / r5r free-flow time. The factors are saved with the
  run and returned in `res$congestion`; the key is never printed or saved. Without a key the Poznań
  factors are used, as before (`congestion = "auto"`, the new default).

## Repeat runs

* A repeat run of a city reuses the timetables, routing day and jobs of its previous run, so it is
  read from the saved steps in seconds; `refresh = TRUE` looks for current timetables.
* Saved steps are keyed by the content of their input files and a method version, not by file times
  or the package version: re-downloaded but unchanged timetables and package updates that do not change
  the calculations no longer trigger a new routing. (Updating to this version routes each city once
  more.)

## Robustness

* GHSL downloads work when R's temporary folder is on another file system (common on Linux): the
  tile was unzipped there and could not be moved into `dir` ("Invalid cross-device link").
* `pc_ghs_download()` and `pc_ghs_tiles()` are now `pc_ghsl_download()` and `pc_ghsl_tiles()`
  (the old names still work, with a warning); their help gives the default epoch (2025), the valid
  epochs and links to the GHSL documentation, and a wrong epoch fails with a clear message.
* `pc_area(crs = )` accepts any projected CRS in metres, for example the CRS of your own boundaries
  (`crs = sf::st_crs(region)`), and refuses geographic ones.
* Every help page states the default of each argument.
* Saved steps, clipped street maps and timetables and GHSL clips are written through a temporary file:
  an interrupted run (for example during the PT routing) no longer leaves a truncated file that the
  next run would reuse and fail on.
* `pc_run_city()` warns at the start when Java 21 is missing or another version would be used, instead
  of failing after the downloads (r5r accepts Java 21 only).
* Commuting areas: a city must lie in the FUA Eurostat lists for it, else the FUA it lies in is used.
  The 2021 file links Stavanger to Trondheim's FUA, Bergen to Stavanger's and Trondheim to Bergen's;
  Stavanger's car reached only 3 % of residents because its region was around Trondheim.
* Missing timetables are no longer counted as high priority: `pc_osm_stops()` reads the bus, tram and
  rail stops mapped in OpenStreetMap, and a cell with no timetable stop within 600 m but a mapped stop
  that no timetable serves becomes "No timetable data" (`timetable_gap`; grey on the map, its own
  column in the city and municipal summaries, `no_timetable_pct` in `pc_coverage()`). Their ratios
  reflect the missing data, so these cells are left out of the local Moran's I, `pc_drivers()`,
  `pc_gwr()` and the mean ratios. Input data that would be *good* are labelled *partial* when 10 % or
  more of the residents have no timetable data.
* Street maps: the smallest Geofabrik subregions are preferred over the country or region that contains
  them (Liverpool: Merseyside, Cheshire, Lancashire and Greater Manchester, 144 MB, instead of all of
  England, 1.5 GB); a single small extract is used without osmium; without osmium the run says how much
  installing it would save.
* When the only timetable of a city's own network is outdated (Wrocław: the catalogue's copy ended in
  2025 and the publisher refuses scripted downloads), its last timetable is used, moved forward by whole
  weeks into the period of the current feeds with the days of the week kept
  (`pc_find_gtfs(shift_outdated = TRUE)`, the default); the run warns and names the links to download
  the current one, which then replaces it when added with `extra_gtfs =`. Before, Wrocław was routed
  with trains only.
* `pc_unit_summary(core = )` leaves out the core city, whose few residents in the commuting-area grid
  are not representative; `pc_run()` does this automatically.
* Areas made with `pc_area()` no longer break the timetable search, map titles or city summaries (an
  attribute lookup matched the list's names).
* Offline tests for the commuting-area split, timetable selection, stops, cache keys, repeat runs,
  TomTom factors and models.
* Saved steps carry a key of their inputs and settings, so changing a setting recomputes only what
  depends on it; interrupted routing resumes only with the same inputs.
* Downloads are atomic: an interrupted download never leaves a truncated file in the cache.
* `pc_unit_summary()` on municipalities that already carry a summary replaces it; GWR legend
  ranges get a third decimal when two would make both ends of a class equal.
* A relative `cache_dir` (e.g. `"cache"`) works: paths are made absolute before timetables are
  clipped and zipped.
* Rail feeds are kept with as few as two stations in the region; constant predictors are dropped
  from the models; very small regions skip the cluster analysis instead of failing.
* `pc_coverage()`: every run reports how complete its input data are (residents within 1 km of a
  stop with service, residents the car reaches) with a quality label, and warns when timetables
  look incomplete; the label is part of the city summary and the printed result.
* Origins without any car connection are set aside instead of being counted as "no PT".
* GTFS: outdated feeds are dropped when current ones exist; the main feed is never dropped; feeds
  without a coverage box but named after the city are considered; feeds that need an API key are
  reported; dates written as `YYYY-MM-DD` are normalised.
* More timetable sources: data.europa.eu (all EU/EFTA countries; datasets naming the city or its
  municipalities), the Lithuanian national feed, and `pc_gtfs_hint()` / `extra_gtfs =` for feeds that
  must be added by hand. A feed's extent is measured from its stops, so large feeds are clipped.
* French cities: timetables from the national access point transport.data.gouv.fr
  (`pc_tdg_candidates()`), matched to the commuting area through INSEE codes; school networks left out.
* Spatial models are skipped (OLS only) when a region has too few origins; a failing model never
  stops a run.
* Very large commuting areas (more than 15,000 origin cells) are routed on merged origin blocks.

## Method and speed

* Population from GHS-POP; jobs from OSM non-residential buildings and points of interest, with GHSL
  volume as fallback.
* Travel-time matrices instead of itineraries; PT time is the fastest trip leaving within 10 minutes
  of the departure time (as r5r itineraries define it); car times routed in reverse from destinations;
  destinations merged into 400 m blocks; every step and download cached.
* Validated against the published Poznań case study (`dev/compare_paper.R`, `dev/poznan_full.R`).
