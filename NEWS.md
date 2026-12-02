# ptcompete 0.1.0

First development release.

* Workflow from study area to investment priority typology: `pc_area()`, `pc_grid()`,
  `pc_population()`, `pc_workplaces()`, `pc_cells()`, `pc_network()`, `pc_route()`,
  `pc_congestion()`, `pc_ratio()`, `pc_origins()`, `pc_stops()`, `pc_typology()`, `pc_drivers()`,
  `pc_map()`, and `pc_run()` to chain them.
* Global inputs: GHS-POP and GHS-BUILT-V tiles are downloaded and clipped (`pc_ghs_download()`); OSM
  buildings and points of interest are extracted with GDAL (`pc_osm_layers()`).
* Workplaces from OSM non-residential floor area and points of interest, with GHSL non-residential
  volume as fallback where OSM building types are sparse.
* Fast routing defaults: single departure minute, reverse car routing (5x fewer searches),
  destinations merged into 400 m blocks, origins with at least 30 residents.
* Shared input cache (`pc_run(cache_dir =)`) keyed by area and input files.
* Validated against the published Poznan case study (`dev/poznan_full.R`).
