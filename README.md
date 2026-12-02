# ptcompeteR <img src="man/figures/logo.svg" align="right" height="120" alt="" />

<!-- badges: start -->
[![R-CMD-check](https://github.com/wozniak2/pt-competeR/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/wozniak2/pt-competeR/actions/workflows/R-CMD-check.yaml)
[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![License: MIT](https://img.shields.io/badge/license-MIT-blue.svg)](LICENSE.md)
<!-- badges: end -->

**ptcompeteR** shows where public transport (PT) cannot compete with the car for commuting, for any
European city, from its name alone. It implements the *Beyond Accessibility* framework: instead of
asking whether residents can reach a stop, it compares door-to-door travel times by PT and by car for
every home–work pair in the metropolitan area, finds where PT is least competitive, and tells planners
*why*: missing stops, infrequent service, or car dominance that service levels do not explain.

```r
res <- pc_run_city("Leipzig")
```

finds the city and its commuting area, downloads the street network, timetables, population and
employment data, routes about three million home–work pairs by car and PT, and returns maps, tables
and models, in about five minutes on a laptop.

<p align="center"><img src="man/figures/README-cities.png" width="760"
alt="PT investment priority classes around Poznań, Leipzig, Groningen and Livorno"></p>

## Installation

```r
# install.packages("remotes")
remotes::install_github("wozniak2/pt-competeR")
```

- **Java 21** is needed for routing ([r5r](https://ipeagit.github.io/r5r/)).
- **osmium** (recommended) clips OpenStreetMap extracts to the region and merges extracts when a region
  crosses a state border: `conda install -c conda-forge osmium-tool`, `apt install osmium-tool` or
  `brew install osmium-tool`. Point `PTCOMPETER_OSMIUM` to the executable if it is not on the `PATH`.

## Example: four European cities

```r
options(java.parameters = "-Xmx16G")   # before any package starts Java
library(ptcompeteR)

runs <- lapply(c(Poznan = "Poznan", Leipzig = "Leipzig", Groningen = "Groningen", Livorno = "Livorno"),
               pc_run_city, cache_dir = "cache")
pc_compare_cities(runs)
```

Every input was found automatically: the city and its Functional Urban Area (Eurostat), the
OpenStreetMap extracts (two German states for Leipzig, two Dutch provinces for Groningen), the current
GTFS feeds of the Mobility Database (Germany's national feed for Leipzig, whose regional feed is no
longer published), the routing day and the number of jobs (Eurostat). Departure 07:00 on a weekday in
December 2026. Livorno was drawn at random from the 225 European cities of 150,000–500,000 residents.

| | Poznań | Leipzig | Groningen | Livorno |
|---|---|---|---|---|
| Commuting area | 2,280 km² | 2,508 km² | 3,015 km² | 254 km² |
| Home–work pairs routed | 3.4 M | 3.1 M | 1.6 M | 24 k |
| Median PT / car time | 69 / 29 min | 71 / 31 min | 69 / 31 min | 55 / 25 min |
| Pairs where PT is comparable (≤ 1.5 × car) | 2.0 % | 4.2 % | 4.1 % | 3.5 % |
| Pairs with a severe deficit (> 2 × car) | 78 % | 71 % | 64 % | 71 % |
| Residents with no PT route to the city | 19 % | 11 % | 21 % | 10 % |
| Residents in high-priority areas | 13 % | 5 % | 16 % | 6 % |
| Jobs reachable in 60 min, PT relative to car | 25 % | 21 % | 19 % | 47 % |
| Spatial clustering (Moran's I) | 0.69 | 0.74 | 0.83 | 0.68 |

Planners usually want the same picture by municipality (`res$units`, `municipality_summary.csv`). For
the Poznań area:

| Municipality | Residents covered | Mean PT/car ratio | No PT route | In high-priority areas |
|---|---|---|---|---|
| Stęszew | 7,721 | 2.0 | 86 % | 53 % |
| Nekla | 2,438 | 1.9 | 94 % | 50 % |
| Kostrzyn | 9,486 | 2.6 | 66 % | 42 % |
| Pobiedziska | 9,838 | 1.7 | 61 % | 31 % |
| Puszczykowo | 6,539 | 2.0 | 20 % | 17 % |

## How the inputs are found

| Input | Source (automatic) | Override |
|---|---|---|
| City boundary and commuting area | Eurostat Urban Audit 2021: the city and its Functional Urban Area, built from census commuting data; elsewhere OpenStreetMap + GHSL | `pc_area()` with your own polygons |
| Residents | GHS-POP 2025, 100 m | `pc_population()` |
| Jobs | OpenStreetMap non-residential buildings and job-related points of interest, scaled to Eurostat city employment; GHSL building volume where OSM building types are sparse | `total_jobs`, `pc_workplaces()` |
| Street network | Geofabrik extracts, clipped and merged with osmium | `pbf` |
| Timetables | Mobility Database: current feeds from the publishers, stale and duplicate entries dropped, national feeds clipped | `gtfs` |
| Routing day | a typical Tuesday–Thursday on which all feeds run | `departure` |
| Peak car times | distance-band congestion factors (TomTom, Poznań 07:00) | `congestion` |

## Outputs

| Object | File | Content |
|---|---|---|
| `res$origins` | `origins.gpkg` | per 200 m residential cell: job-weighted PT/car ratio, PT and car times, jobs reachable by PT and car in 30/45/60 min, transfers, walking and waiting shares, nearest stop and its departures, LISA cluster, **PT investment priority class** |
| `res$destinations` | `destinations.gpkg` | per workplace block: residents who can reach it by car, by PT, and with PT comparable to the car |
| `res$units` | `municipality_summary.csv` | per municipality (Eurostat LAU): residents, mean ratio, share without PT, share per priority class |
| `res$od` | – | every home–work pair: car and PT time, PT access, wait, ride, transfer and egress time, boardings, ratio, class |
| `res$drivers` | – | OLS, spatial error and spatial Durbin models of the ratio with direct, indirect and total effects |
| `res$summary` | `city_summary.csv` | one-row city summary; `pc_compare_cities()` stacks several |
| `pc_map()` | – | priority map |

### The typology

Residential cells in High–High clusters of the PT/car ratio (local Moran's I), and cells with no PT
itinerary at all, are classified by residents, distance to the nearest stop and departures there:

| Class | Meaning |
|---|---|
| High priority – no nearby stop | populated, nearest stop ≥ 600 m |
| High priority – infrequent service | populated, stop nearby but few departures, or no PT route to the city |
| Medium priority | populated, stop 300–600 m, adequate frequency |
| Unexplained car dominance | populated, stop < 300 m with adequate frequency, yet PT still uncompetitive |

## Validation

The package reproduces the published Poznań case study, which used an address-level population
register, the national topographic database, the business register and detailed itineraries
(`dev/compare_paper.R`, `dev/poznan_full.R`).

| | Package, paper's inputs | Package, global inputs | Published |
|---|---|---|---|
| Median PT / car time | 70 / 28 min | 69 / 28 min | 69 / 28 min |
| Pairs: comparable / moderate / severe | 1.9 / 16.5 / 81.6 % | 2.0 / 16.1 / 81.9 % | 2.1 / 16.0 / 81.9 % |
| Origin ratio, correlation with published (Spearman) | 0.94 | 0.90 | – |
| Residents in *unexplained car dominance* | 12 % | 15 % | 12 % |

<p align="center"><img src="man/figures/README-poznan-comparison.png" width="900"
alt="Published typology and the package's typology for Poznań, side by side"></p>

## Speed

r5r runs one search per origin and reaches all destinations at once, so run time follows the number of
residential cells. Travel-time matrices replace full itineraries, car times are routed in reverse
from each workplace block (5 × fewer searches), destinations are merged into 400 m blocks, and every
download and step is cached, so a second run of a city takes seconds. The published Poznań analysis
took hours and 120 GB of itineraries; the package needs about two minutes and under 50 MB per run.

## Your own inputs

Every step is a function (`pc_area()`, `pc_population()`, `pc_workplaces()`, `pc_cells()`,
`pc_route()`, `pc_typology()`, …) and `pc_run()` chains them for any boundary, OSM file and GTFS feeds,
inside or outside Europe. See `vignette("ptcompeteR")`.

## Citation

Please cite the paper that introduced the framework (`citation("ptcompeteR")`).

## License

MIT © ptcompeteR authors. Data keep their own licences: OpenStreetMap (ODbL), GHSL (CC BY 4.0),
Eurostat GISCO (© EuroGeographics for administrative boundaries), GTFS feeds (per publisher).
