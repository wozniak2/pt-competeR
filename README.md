# ptcompeteR <img src="man/figures/logo.svg" align="right" height="128" alt="ptcompeteR logo" />

<!-- badges: start -->
[![R-CMD-check](https://github.com/wozniak2/pt-competeR/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/wozniak2/pt-competeR/actions/workflows/R-CMD-check.yaml)
[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![License: MIT](https://img.shields.io/badge/license-MIT-blue.svg)](LICENSE.md)
<!-- badges: end -->

**Where can public transport not compete with the car, and why?** ptcompeteR answers this for any
European city, from its name alone.

It implements the *Beyond Accessibility* framework. Instead of asking whether residents can reach a
stop, it compares door-to-door travel times by public transport (PT) and by car for every home–work
pair in the metropolitan area, finds where PT is least competitive, and sorts those places by the
likely cause: **no stop nearby**, **infrequent service**, or **car dominance that service levels do
not explain**.

```r
res <- pc_run_city("Leipzig")
```

One call finds the city and its commuting area, downloads the street network, timetables, population
and employment data, routes about three million home–work pairs by car and by PT, and returns maps,
tables and models, in about five minutes on a laptop.

<p align="center"><img src="man/figures/README-cities.png" width="820"
alt="Maps of PT investment priority areas around Poznań, Leipzig, Groningen and Livorno"></p>

## Contents

[Installation](#installation) · [Quick start](#quick-start) · [What you get](#what-you-get) ·
[Comparing cities](#comparing-cities) · [How the inputs are found](#how-the-inputs-are-found) ·
[The typology](#the-typology) · [Validation](#validation) · [How far does it travel?](#how-far-does-it-travel) · [Speed](#speed) ·
[Your own data](#your-own-data) · [Citation](#citation)

## Installation

```r
# install.packages("remotes")
remotes::install_github("wozniak2/pt-competeR")
```

| Requirement | Why | How |
|---|---|---|
| **Java 21** | routing with [r5r](https://ipeagit.github.io/r5r/) | [Adoptium Temurin 21](https://adoptium.net/) |
| **osmium** (recommended) | clips OpenStreetMap extracts to the region and merges them when a region crosses a border | `conda install -c conda-forge osmium-tool` · `apt install osmium-tool` · `brew install osmium-tool`; set `PTCOMPETER_OSMIUM` if it is not on the `PATH` |

## Quick start

```r
options(java.parameters = "-Xmx16G")   # memory for routing; set before anything starts Java
library(ptcompeteR)

res <- pc_run_city("Poznan", cache_dir = "cache")
res
```

```
── ptcompeteR — Poznań ─────────────────────────────────────────────────────────
Routing day "2026-12-08" · region 2280 km² · core 262 km²
6,121 residential cells × 561 workplace blocks = 3,433,881 pairs (84.4% of residents)
Median PT 69.5 min vs car 28.8 min · median ratio 2.41
PT comparable to the car on 2.2% of pairs; 13.4% of residents in high-priority areas
  High priority - no nearby stop: 16,578 residents in 395 cells
  High priority - infrequent service: 11,330 residents in 249 cells
  Medium priority: 3,042 residents in 67 cells
  Unexplained car dominance: 6,566 residents in 133 cells
pc_map(res$origins, res$area) · res$units · res$drivers$impacts
```

```r
pc_map(res$origins, res$area, title = "Poznań")   # priority map
pc_plot_distance(res)                             # PT/car ratio by trip length
res$units                                         # one row per municipality
```

<table>
<tr>
<td width="50%"><img src="man/figures/README-map.png" alt="Priority map of the Poznań metropolitan area"></td>
<td width="50%"><img src="man/figures/README-distance.png" alt="PT/car travel-time ratio by trip length in Poznań"></td>
</tr>
</table>

Run the same city again and every step comes from the cache in seconds; change a setting and only the
steps that depend on it are recomputed.

## What you get

| Object | Saved as | Content |
|---|---|---|
| `res$origins` | `origins.gpkg` | per 200 m residential cell: job-weighted PT/car ratio, PT and car times, jobs reachable by PT and car within 30/45/60 min, transfers, walking and waiting shares, nearest stop and its departures, cluster, **priority class** |
| `res$destinations` | `destinations.gpkg` | per workplace block: residents who reach it by car, by PT, and with PT comparable to the car |
| `res$units` | `municipality_summary.csv` | per municipality: residents, mean ratio, share without any PT route, share in each priority class |
| `res$od` | – | every home–work pair: car and PT time; PT access, wait, ride, transfer and egress time; boardings; ratio and class |
| `res$drivers` | – | OLS, spatial error and spatial Durbin models of the ratio, with direct, indirect and total effects |
| `res$summary` | `city_summary.csv` | one row of headline indicators |

Municipalities are where planning decisions are made. For the Poznań area, the municipalities with the
largest share of residents in high-priority areas:

| Municipality | Residents covered | Mean PT/car ratio | No PT route | In high-priority areas |
|---|---:|---:|---:|---:|
| Stęszew | 7,721 | 2.0 | 86 % | 53 % |
| Nekla | 2,438 | 1.9 | 94 % | 50 % |
| Kostrzyn | 9,486 | 2.6 | 66 % | 42 % |
| Pobiedziska | 9,838 | 1.7 | 61 % | 31 % |
| Puszczykowo | 6,539 | 2.0 | 20 % | 17 % |

## Comparing cities

```r
runs <- lapply(c("Poznan", "Leipzig", "Groningen", "Livorno"), pc_run_city, cache_dir = "cache")
cmp <- pc_compare_cities(runs)
pc_plot_cities(cmp)
```

<p align="center"><img src="man/figures/README-compare.png" width="820"
alt="Four indicators of PT competitiveness compared across Poznań, Leipzig, Groningen and Livorno"></p>

All inputs were found automatically: two German states for Leipzig's OpenStreetMap data and Germany's
national timetable (its regional feed is no longer published), two Dutch provinces and the Dutch national
feed for Groningen. Livorno was drawn at random from the 225 European cities of 150,000–500,000
residents.

| | Poznań | Leipzig | Groningen | Livorno |
|---|---:|---:|---:|---:|
| Commuting area (Eurostat FUA) | 2,280 km² | 2,508 km² | 3,015 km² | 254 km² |
| Home–work pairs routed | 3.4 M | 3.1 M | 1.6 M | 24 k |
| Median PT / car time | 70 / 29 min | 71 / 31 min | 69 / 31 min | 55 / 25 min |
| Pairs where PT is comparable (≤ 1.5 × car) | 2.2 % | 4.2 % | 4.1 % | 3.5 % |
| Pairs with a severe deficit (> 2 × car) | 78 % | 71 % | 64 % | 71 % |
| Residents with no PT route to the city | 19 % | 10 % | 21 % | 10 % |
| Residents in high-priority areas | 13 % | 5 % | 16 % | 6 % |
| Jobs within 60 min, PT as % of car | 25 % | 21 % | 19 % | 47 % |
| Spatial clustering (Moran's I) | 0.69 | 0.74 | 0.83 | 0.68 |
| First run, downloads included | 3 min | 5 min | 9 min | 2 min |

## How the inputs are found

| Input | Source, found automatically | Your own |
|---|---|---|
| City and commuting area | Eurostat Urban Audit 2021: the city and its Functional Urban Area, defined from census commuting (≥ 15 % of workers commute to the city); outside Europe, OpenStreetMap + GHSL | `area = pc_area(core, region)` |
| Residents | GHS-POP 2025, 100 m | `pc_population()` |
| Jobs | OpenStreetMap non-residential floor area and job-related points of interest, scaled to Eurostat city employment; GHSL building volume where OSM building types are sparse | `total_jobs`, `pc_workplaces()` |
| Street network | Geofabrik extracts, clipped (and merged across borders) with osmium | `pbf` |
| Timetables | Mobility Database, plus transport.data.gouv.fr for France: current feeds from the publishers; outdated, duplicate and school-only feeds dropped; national feeds added when the city's own feed is missing, clipped to the region | `gtfs` |
| Routing day | a typical Tuesday–Thursday on which every feed runs | `departure` |
| Peak car times | distance-band congestion factors (TomTom, Poznań 07:00 peak) | `congestion` |

## The typology

Residential cells in clusters of uncompetitive PT (High–High clusters of local Moran's I on the PT/car
ratio), and cells with no PT route to the city at all, are classified by their residents, the distance
to the nearest stop, and the departures there:

| | Class | Meaning |
|---|---|---|
| <img src="man/figures/swatch-nostop.svg" width="14"> | High priority – no nearby stop | populated, nearest stop 600 m or more away |
| <img src="man/figures/swatch-infreq.svg" width="14"> | High priority – infrequent service | populated, stop nearby but few departures, or no PT route to the city |
| <img src="man/figures/swatch-medium.svg" width="14"> | Medium priority | populated, stop 300–600 m away with adequate frequency |
| <img src="man/figures/swatch-unexpl.svg" width="14"> | Unexplained car dominance | populated, frequent stop within 300 m, yet PT still uncompetitive |

The colours are checked for colour-vision deficiencies with all four classes on screen (`pc_palette()`).

## Validation

ptcompeteR reproduces the published Poznań case study, which used an address-level population
register, the national topographic database, the business register and detailed itineraries
(`dev/compare_paper.R`, `dev/poznan_full.R`).

| | Package, paper's inputs | Package, global inputs | Published |
|---|---:|---:|---:|
| Median PT / car time | 70 / 28 min | 69 / 28 min | 69 / 28 min |
| Pairs: comparable / moderate / severe deficit | 1.9 / 16.5 / 81.6 % | 2.0 / 16.1 / 81.9 % | 2.1 / 16.0 / 81.9 % |
| Origin PT/car ratio, rank correlation with published | 0.94 | 0.90 | – |
| Residents in *unexplained car dominance* | 12 % | 15 % | 12 % |

<p align="center"><img src="man/figures/README-poznan-comparison.png" width="900"
alt="Published typology for Poznań next to the package's typology from the paper's inputs and from global inputs"></p>

## How far does it travel?

Results are only as good as the open timetables behind them, so every run checks its own input data
(`pc_coverage()`) and labels it *good*, *partial* or *incomplete*. The labels are printed with the
results, stored in the city summary, and a warning explains what to do when timetables look incomplete.

To see what that means across Europe, `dev/batch_cities.R` ran `pc_run_city()` on 20 randomly drawn
cities of 150,000–500,000 residents, with no manual input at all:

| City | Country | Input data | Residents near a served stop | Car reaches | PT comparable (pairs) | Residents in high-priority areas |
|---|---|---|---:|---:|---:|---:|
| Lens | France | good | 99 % | 100 % | 0.3 % | 5 % |
| Magdeburg | Germany | good | 99 % | 100 % | 4.9 % | 9 % |
| Arnhem | Netherlands | good | 98 % | 100 % | 1.9 % | 4 % |
| Haarlemmermeer | Netherlands | good | 97 % | 100 % | 1.8 % | 12 % |
| Sintra | Portugal | good | 93 % | 100 % | 0.5 % | 28 % |
| Cork | Ireland | good | 92 % | 100 % | 0.4 % | 30 % |
| Oldenburg | Germany | good | 85 % | 100 % | 1.4 % | 27 % |
| Reims | France | partial | 75 % | 100 % | 2.1 % | 44 % |
| Stavanger | Norway | incomplete | 100 % | 3 % | 13.6 % | 2 % |
| Santander | Spain | incomplete | 59 % | 100 % | 3.5 % | 52 % |
| Kaunas | Lithuania | incomplete | 50 % | 98 % | 1.5 % | 65 % |
| Iași | Romania | incomplete | 37 % | 100 % | 1.2 % | 56 % |
| Bytom | Poland | incomplete | 29 % | 100 % | 10.2 % | 58 % |
| Bari | Italy | incomplete | 26 % | 100 % | 1.6 % | 68 % |
| Caserta | Italy | incomplete | 25 % | 100 % | 22.1 % | 64 % |
| Plzeň | Czechia | incomplete | 15 % | 100 % | 0.7 % | 77 % |
| Braga | Portugal | incomplete | 8 % | 100 % | 0.3 % | 89 % |
| Las Rozas de Madrid | Spain | slow | – | – | – | – |
| Linköping | Sweden | no usable timetables | – | – | – | – |
| Debrecen | Hungary | no usable timetables | – | – | – | – |

Where the cities' own buses and trams are published openly, the analysis runs end to end from the
name alone; with the four cities above, 11 of 24 cities give *good* results with no manual input. The
limiting factor is open timetable data, not the method:

- **Incomplete**: the catalogue has the region's trains or coaches but not the city network (Plzeň,
  Bytom, Braga, Bari), or the city network needs an API key (Santander). Download the missing feed and
  pass it with `pc_run_city(..., gtfs = c(...))`; everything else stays automatic.
- **France** is covered by the national access point transport.data.gouv.fr, which publishes every
  network: Lens and Reims went from *incomplete* to *good* and *partial* with it.
- **Stavanger**: the car reaches only 3 % of residents in a fjord region whose roads depend on tunnels
  and ferries; the run is flagged rather than reported as a PT gap.
- **Las Rozas de Madrid** shares its commuting area with Madrid (6 million residents): the run is
  capped at 13,500 merged origin blocks and takes about 50 minutes.
- **Linköping** and **Debrecen**: no open, current timetable in the catalogue (Sweden publishes
  behind an API key).

## Speed

r5r runs one search per residential cell and reaches all destinations at once, so run time follows the
number of residential cells. Travel-time matrices replace full itineraries, car times are routed in
reverse from each workplace block (5 × fewer searches), destinations are merged into 400 m blocks, and
every download and step is cached. The published Poznań analysis took hours and 120 GB of itineraries;
ptcompeteR needs about two minutes and stores under 50 MB per city.

## Your own data

Every step is its own function (`pc_area()`, `pc_population()`, `pc_workplaces()`, `pc_cells()`,
`pc_route()`, `pc_typology()`, `pc_drivers()`, …), and `pc_run()` chains them for any boundary,
OpenStreetMap file and timetables, inside or outside Europe. See `vignette("ptcompeteR")`.

## Citation

Please cite the paper that introduced the framework: `citation("ptcompeteR")`.

## License

MIT © ptcompeteR authors. The data keep their own licences: OpenStreetMap (ODbL), GHSL (CC BY 4.0),
Eurostat GISCO (© EuroGeographics for the administrative boundaries), GTFS feeds (per publisher).
