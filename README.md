# ptcompete <img src="man/figures/logo.svg" align="right" height="120" alt="" />

<!-- badges: start -->
[![R-CMD-check](https://github.com/wozniak2/ptcompete/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/wozniak2/ptcompete/actions/workflows/R-CMD-check.yaml)
[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![License: MIT](https://img.shields.io/badge/license-MIT-blue.svg)](LICENSE.md)
<!-- badges: end -->

**ptcompete** diagnoses where public transport (PT) cannot compete with the car for commuting, in any
city that publishes a GTFS feed. It implements the *Beyond Accessibility* framework: instead of asking
whether residents can reach a stop, it compares door-to-door travel times by PT and by car for every
home–work cell pair, finds where PT is least competitive, and tells planners *why* — missing stops,
infrequent service, or car dominance that service levels do not explain.

Everything runs on open, global data: GHSL population, OpenStreetMap buildings and points of interest,
OpenStreetMap streets and GTFS timetables. A metropolitan area of 2,000 km² runs in about two minutes on
a laptop.

<p align="center"><img src="man/figures/README-poznan-typology.png" width="560"
alt="PT investment priority classes of residential cells around Poznań, Poland"></p>

## Installation

```r
# install.packages("remotes")
remotes::install_github("wozniak2/ptcompete")
```

Routing uses [r5r](https://ipeagit.github.io/r5r/), which needs a Java Development Kit 21.

## Quick start

```r
options(java.parameters = "-Xmx16G")   # before any package loads Java
library(ptcompete)

area <- pc_area(core = sf::st_read("core_city.gpkg"),         # destinations (workplaces)
                region = sf::st_read("commuting_region.gpkg")) # origins (residents)

res <- pc_run(
  area, dir = "runs/mycity", cache_dir = "runs/cache",
  pbf = "mycity_streets.osm.pbf",                 # OSM extract clipped to the region
  gtfs = c("city_buses.zip", "regional_rail.zip"),
  departure = as.POSIXct("2025-11-27 07:00:00"),  # a weekday covered by every feed
  total_jobs = 370000,                            # registered employment in the core
  congestion = pc_congestion_poznan()             # or your own distance-band factors
)

pc_map(res$origins, area)          # investment priority map
attr(res$origins, "summary")       # cells and residents per class
res$drivers$impacts                # spatial Durbin direct / indirect / total effects
```

## Workflow

| Step | Function | Data |
|---|---|---|
| Study area | `pc_area()` | core city and commuting region polygons |
| Inputs | `pc_ghs_download()`, `pc_osm_layers()` | GHS-POP and GHS-BUILT-V tiles (downloaded), OSM `.pbf` |
| Residents | `pc_grid()`, `pc_population()` | GHS-POP 2025 on a 200 m grid |
| Jobs | `pc_workplaces()` | OSM non-residential floor area (0.8) + job-related points of interest (0.2); GHSL non-residential volume where OSM building types are sparse |
| Cells | `pc_cells()` | origins in the region, destinations in the core |
| Routing | `pc_network()`, `pc_route()` | r5r: car and walk + transit, one departure minute |
| Peak car times | `pc_congestion()` | distance-band congestion factors |
| Competitiveness | `pc_ratio()`, `pc_origins()`, `pc_pair_summary()` | PT/car ratio per pair, job-weighted per origin |
| Typology | `pc_stops()`, `pc_typology()` | local Moran's I clusters + stop distance and frequency |
| Drivers | `pc_drivers()` | OLS, spatial error and spatial Durbin models |
| Everything | `pc_run()` | resumable, every step saved to disk |

### The typology

Origins in High–High clusters of the PT/car ratio, and origins with no PT itinerary at all, are
classified by residents, distance to the nearest stop and departures at that stop:

| Class | Meaning |
|---|---|
| High priority – no nearby stop | populated, nearest stop ≥ 600 m |
| High priority – infrequent service | populated, stop nearby but few departures, or no PT route to the core |
| Medium priority | populated, stop 300–600 m, adequate frequency |
| Unexplained car dominance | populated, stop < 300 m with adequate frequency, yet PT still uncompetitive |
| Low priority | few residents |

## Speed

r5r runs one search per origin and reaches all destinations at once, so run time follows the number
of origins. The defaults are set for speed:

- origin cells need ≥ 30 residents; destinations are merged into 400 m job-weighted blocks (≥ 50 jobs);
- PT is routed for a single departure minute with travel-time matrices, not full itineraries;
- car times are routed in reverse, from each destination to all origins (5× fewer searches, results
  within a minute of forward routing);
- results are written in chunks and inputs are cached by a key of the area and input files.

Poznań (2,153 km², 2,250 origins × 596 destinations): routing 0.7 min, whole workflow 1.8 min; the
routing output is under 20 MB.

## Validation

`dev/poznan_full.R` reruns the published Poznań case study from global inputs only and compares the
results with the original analysis, which used an address-level population register, the national
topographic database and the business register.

| | ptcompete defaults | Published |
|---|---|---|
| Median PT / car time | 70 / 26 min | 69 / 28 min |
| Global Moran's I of the origin ratio | 0.62 | 0.66 |
| Origin ratio, correlation with published (Spearman) | 0.88 | – |
| Published High–High cells found again | 74 % | – |

Lowering the residents cutoff to 10 (`pc_cells(min_pop = 10)`) keeps 86 % of residents instead of 58 %
(6,191 instead of 2,250 origins) and raises the correlation with the published ratio to 0.81 (Pearson).

## Citation

If you use ptcompete, please cite the paper that introduced the framework (see `citation("ptcompete")`).

## License

MIT © ptcompete authors. Data sources keep their own licences: OpenStreetMap (ODbL),
GHSL (CC BY 4.0), GTFS feeds (per publisher).
