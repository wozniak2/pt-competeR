# ptcompeteR <img src="man/figures/logo.svg" align="right" height="128" alt="ptcompeteR logo" />

<!-- badges: start -->
[![R-CMD-check](https://github.com/wozniak2/pt-competeR/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/wozniak2/pt-competeR/actions/workflows/R-CMD-check.yaml)
[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![License: MIT](https://img.shields.io/badge/license-MIT-blue.svg)](LICENSE.md)
<!-- badges: end -->

**Where can public transport not compete with the car, and why?** ptcompeteR answers this for any
European city, from its name alone.

It implements the *Beyond Accessibility* framework: it compares door-to-door travel times by public
transport (PT) and by car for every home–work pair in the metropolitan area, finds where PT is least
competitive, and sorts those places by the likely cause: **no stop nearby**, **infrequent service**,
or **car dominance that service levels do not explain**.

One call, `pc_run_city("Leipzig")`, finds the city and its commuting area, downloads the street
network, timetables, population and employment data, routes about three million home–work pairs by
car and by PT, and returns maps, tables and models in a few minutes ([running time](#running-time)).

> **The best results come from complete timetables and a TomTom key.** The automatic run uses the
> timetables and traffic data it can find; where a city's feed is outdated or missing, or car peak
> times matter, [add your own GTFS feeds and a free TomTom key](#for-the-best-results).

<p align="center"><img src="man/figures/README-cities.png" width="820"
alt="Maps of PT investment priority areas around Poznań, Leipzig, Groningen and Livorno"></p>

[Installation](#installation) · [Quick start](#quick-start) · [Running time](#running-time) ·
[What you get](#what-you-get) · [Comparing cities](#comparing-cities) ·
[How the inputs are found](#how-the-inputs-are-found) · [The typology](#the-typology) ·
[Where more frequent service helps most](#where-more-frequent-service-helps-most) ·
[Validation](#validation) · [Your own data](#your-own-data)

## Installation

```r
# install.packages("remotes")
remotes::install_github("wozniak2/pt-competeR")
```

| Requirement | Why | How |
|---|---|---|
| **Java 21** (exactly: r5r refuses other versions; point `JAVA_HOME` to it) | routing with [r5r](https://CRAN.R-project.org/package=r5r) | [Adoptium Temurin 21](https://adoptium.net/) |
| **osmium** (recommended) | clips OpenStreetMap extracts to the region and merges them across borders | `conda install -c conda-forge osmium-tool` · `apt install osmium-tool` · `brew install osmium-tool`; set `PTCOMPETER_OSMIUM` if it is not on the `PATH` |
| **GWmodel** (optional) | the [frequency map](#where-more-frequent-service-helps-most) | `install.packages("GWmodel")` |

## Quick start

```r
options(java.parameters = "-Xmx16G")   # memory for routing; set before anything starts Java
library(ptcompeteR)

res <- pc_run_city("Poznan")
res
```

```
── ptcompeteR — Poznań ─────────────────────────────────────────────────────────
Routing day "2026-12-08" · region 2280 km² · core 262 km²
6,121 residential cells × 561 workplace blocks = 3,433,881 pairs
Residential cells hold 84.4% of the residents outside the core city
Median PT 69.5 min vs car 28.8 min · median ratio 2.41
PT comparable to the car on 2.2% of pairs; 9% of residents in high-priority areas
✔ Input data good: 91.9% of residents within 1 km of a served stop, car reaches 100%
High priority - no nearby stop: 7,491 residents in 194 cells
High priority - infrequent service: 11,257 residents in 247 cells
Medium priority: 3,081 residents in 68 cells
Unexplained car dominance: 6,639 residents in 134 cells
No timetable data: 15,249 residents in 586 cells
More frequent service would lower the ratio most for 40,700 residents (local GWR, top quarter of effects)
pc_map(res) · pc_map_gwr(res) · res$units · res$drivers$impacts
```

```r
pc_map(res)                # priority map with the main network
pc_plot_distance(res)      # PT/car ratio by trip length
res$units                  # one row per municipality
```

<table>
<tr>
<td width="50%"><img src="man/figures/README-map.png" alt="Priority map of the Poznań metropolitan area"></td>
<td width="50%"><img src="man/figures/README-distance.png" alt="PT/car travel-time ratio by trip length in Poznań"></td>
</tr>
</table>

### For the best results

The analysis is only as good as its inputs. Two of them are worth checking for every city:

1. **Complete, current GTFS feeds**: the city's buses and trams, suburban buses and regional rail.
   Catalogues sometimes hold an outdated copy or miss a network. Wrocław's city feed, for example, is
   listed with a timetable that ended in 2025, and its publisher refuses scripted downloads. When no
   current timetable of a city's own network can be downloaded, the last one is used, moved forward
   by whole weeks (the days of the week are kept), and the run warns. Service may have changed since,
   and a network missing from every catalogue leaves most residents with no PT. Look at the `Input data`
   line of the printed result (also `res$coverage`) and at the run's warnings, which name the missing
   or outdated feed and where to get it. Places with a stop in OpenStreetMap that no timetable serves
   are shown in grey as "No timetable data" rather than as high priority.
   When the data look incomplete, download the feeds in a browser and add them with `extra_gtfs =`;
   `pc_gtfs_hint("PL")` names where a country publishes them.
2. **A TomTom API key**, so that car peak times come from the city's own traffic instead of factors
   measured for Poznań. The TomTom API is free for a limited number of requests, enough for several
   cities a day ([details](#city-specific-congestion-with-a-tomtom-key)).

```r
options(ptcompeteR.tomtom_key = "your key")
res <- pc_run_city("Wroclaw", extra_gtfs = "OtwartyWroclaw_rozklad_jazdy_GTFS.zip")
```

## Running time

A city takes a few minutes on a laptop with 16 GB of memory for Java. Most of it is routing, which grows
with the number of residential cells:

| | Poznań | Leipzig | Groningen | Livorno |
|---|---:|---:|---:|---:|
| Residential cells | 6,121 | 4,983 | 5,278 | 205 |
| First run | 4 min | 5 min | 3 min | 22 s |
| Repeat run | 15 s | 15 s | 15 s | 7 s |

- **The first city in a country** also downloads its OpenStreetMap extract and timetables (100 MB to a
  few GB): add 5–15 minutes. Later cities in that country reuse them.
- **Large metropolitan areas** are capped at 15,000 origin cells (more are merged into larger blocks);
  the Madrid area takes about 50 minutes.
- **A repeat run** reuses the timetables and routing day of the previous run and reads every step from
  the cache; a changed setting recomputes only what depends on it. `refresh = TRUE` looks for current
  timetables and a new routing day.
- **Disk space**: downloads are kept in one cache shared by all cities (`pc_cache_dir()`), a few GB
  per country. `pc_cache_info()` shows what it holds; `pc_cache_clear("networks")` frees the largest
  part, which is rebuilt in about a minute when needed.

The console reports each stage as it starts and finishes, with its time (`✔ Timetables (GTFS) [4 s]`),
a progress bar with the time left for the PT routing, and the total (`✔ Done in 4.1 min`).

## What you get

| Object | Saved as | Content |
|---|---|---|
| `res$origins` | `origins.gpkg` | per 200 m residential cell: job-weighted PT/car ratio, PT and car times, jobs reachable within 30/45/60 min, transfers, walking and waiting shares, nearest stop and its departures, cluster, **priority class** |
| `res$destinations` | `destinations.gpkg` | per workplace block: residents who reach it by car, by PT, and with PT comparable to the car |
| `res$units` | `municipality_summary.csv` | per municipality: residents, mean ratio, share without any PT route, share in each priority class |
| `res$od` | – | every home–work pair: car and PT time; access, wait, ride, transfer and egress time; boardings; ratio and class |
| `res$drivers` | – | OLS, spatial error and spatial Durbin models of the ratio, with direct, indirect and total effects |
| `res$gwr` | – | local effect of departure frequency on the ratio, per residential cell (`pc_map_gwr(res)`) |
| `res$summary` | `city_summary.csv` | one row of headline indicators |

## Comparing cities

```r
runs <- lapply(c("Poznan", "Leipzig", "Groningen", "Livorno"), pc_run_city)
cmp <- pc_compare_cities(runs)
pc_plot_cities(cmp)
```

<p align="center"><img src="man/figures/README-compare.png" width="820"
alt="Four indicators of PT competitiveness compared across Poznań, Leipzig, Groningen and Livorno"></p>

| | Poznań | Leipzig | Groningen | Livorno |
|---|---:|---:|---:|---:|
| Commuting area | 2,280 km² | 2,508 km² | 2,377 km² | 252 km² |
| Home–work pairs routed | 3.4 M | 3.1 M | 1.4 M | 24 k |
| Median PT / car time | 70 / 29 min | 71 / 31 min | 69 / 31 min | 55 / 25 min |
| Pairs where PT is comparable (≤ 1.5 × car) | 2.2 % | 4.2 % | 4.1 % | 4.7 % |
| Pairs with a severe deficit (> 2 × car) | 78 % | 71 % | 65 % | 68 % |
| Residents with no PT route to the city | 19 % | 10 % | 20 % | 9 % |
| Residents in high-priority areas | 9 % | 5 % | 14 % | 4 % |
| Residents near stops with no timetable data | 7 % | 0.3 % | 0.3 % | 1 % |
| Jobs within 60 min, PT as % of car | 25 % | 21 % | 21 % | 49 % |
| Spatial clustering (Moran's I) | 0.69 | 0.74 | 0.83 | 0.66 |

All inputs were found automatically, including two German states for Leipzig's OpenStreetMap data
and Germany's national timetable (its regional feed is no longer published). Livorno was drawn at
random from the 225 European cities of 150,000–500,000 residents. Car times use the Poznań peak
factors in every city here, so the table matches the validation below; with a TomTom key they are
measured for each city (see below).

## How the inputs are found

| Input | Source, found automatically | Your own |
|---|---|---|
| City and commuting area | Eurostat Urban Audit 2021: the city and its Functional Urban Area (≥ 15 % of workers commute to the city); where several cities share an FUA (Groningen and Assen), municipalities drawn more strongly to another city are left out; offshore islands are dropped; outside Europe, OpenStreetMap + GHSL | `area = pc_area(core, region)` |
| Residents | GHS-POP 2025, 100 m | `pc_population()` |
| Jobs | OpenStreetMap non-residential floor area and job-related points of interest, scaled to Eurostat city employment | `total_jobs`, `pc_workplaces()` |
| Street network | the smallest Geofabrik extracts that cover the region (Merseyside, Cheshire, Lancashire and Greater Manchester for Liverpool rather than all of England), clipped and merged with osmium | `pbf` |
| Timetables | Mobility Database, national access points (France, Lithuania) and the European data portal; outdated, duplicate and school-only feeds dropped; national feeds added when the city's own is missing; when only an outdated timetable of the city's own network exists, it is moved forward by whole weeks | `gtfs`, `extra_gtfs` |
| Routing day | a typical Tuesday–Thursday on which every feed runs | `departure` |
| Peak car times | distance-band congestion factors measured with TomTom for the city when you set a TomTom API key (see below), otherwise those measured for Poznań's 07:00 peak | `congestion` |

### City-specific congestion with a TomTom key

r5r gives free-flow car times. By default they are scaled to the morning peak with factors by trip
length that were measured with TomTom for Poznań (×0.99–1.25), a moderate European peak. With a TomTom
API key the factors are measured for each city instead: a sample of 300 home–work pairs, spread
over distance bands, is sent to the TomTom Routing API for the car time at the routing hour on that
weekday (typical traffic), and each band's factor is the median of TomTom time / r5r time.
Measured factors differ between cities: ×0.73–0.88 for Groningen and ×0.76–0.89 for Livorno, so
their car is faster than with the Poznań factors and PT is comparable on fewer pairs.

**The TomTom API is free for a limited number of requests**: a free developer account at
[TomTom for developers](https://docs.tomtom.com/) includes, at the time of writing, 2,500
non-tile requests a day (Routing included; see [TomTom pricing](https://docs.tomtom.com/pricing)),
enough for about eight cities a day at no cost. A city's factors are saved with its run, so a repeat
run sends no requests.

```r
options(ptcompeteR.tomtom_key = "your key")   # this session; or TOMTOM_API_KEY in ~/.Renviron
res <- pc_run_city("Groningen")
res$congestion                                  # the factors measured for the city
```

The key is only sent to TomTom; ptcompeteR never prints it or writes it to a file. Without a key (or
when TomTom does not answer) the Poznań factors are used and the console says so. `congestion = NULL`
gives free-flow car times, and your own factors can be passed as a table (`pc_congestion_poznan()`
shows the format).

## The typology

Residential cells in clusters of uncompetitive PT (High–High clusters of local Moran's I on the PT/car
ratio), and cells with no PT route to the city, are classified by residents, distance to the nearest
stop and departures there:

| | Class | Meaning |
|---|---|---|
| <img src="man/figures/swatch-nostop.svg" width="14" alt="red swatch"> | High priority – no nearby stop | populated, nearest stop 600 m or more away |
| <img src="man/figures/swatch-infreq.svg" width="14" alt="orange swatch"> | High priority – infrequent service | populated, stop nearby but few departures, or no PT route to the city |
| <img src="man/figures/swatch-medium.svg" width="14" alt="green swatch"> | Medium priority | populated, stop 300–600 m away with adequate frequency |
| <img src="man/figures/swatch-unexpl.svg" width="14" alt="violet swatch"> | Unexplained car dominance | populated, frequent stop within 300 m, yet PT still uncompetitive |
| <img src="man/figures/swatch-notimetable.svg" width="14" alt="grey swatch"> | No timetable data | no timetable stop within 600 m, but a stop mapped in OpenStreetMap that no timetable serves: missing data, not a result. These cells are not counted as high priority and are left out of the clusters and the models |

## Where more frequent service helps most

`res$drivers` gives one effect of departure frequency for the whole region. A geographically weighted
regression (`pc_gwr()`, as in the reference study) lets it vary from place to place, and
`pc_map_gwr(res)` maps where 10 more departures a day at the nearest stop would lower the PT/car ratio
most. `pc_run_city()` fits the model automatically when GWmodel is installed:

```r
install.packages("GWmodel")                 # once, before pc_run_city()
res <- pc_run_city("Poznan")

pc_map_gwr(res)                             # the map below
res$gwr$summary                             # residents and effect range per class
res$gwr$origins                             # per cell: local coefficient, t, adjusted p, class

ggplot2::ggsave("poznan_gwr.png", pc_map_gwr(res), width = 7, height = 7.8, dpi = 150)
```

If GWmodel was installed after the run, fit the model on the saved cells and pass the study area:

```r
gw <- pc_gwr(res$origins)
pc_map_gwr(gw, res$area, network = res$network)
```

<p align="center"><img src="man/figures/README-gwr.png" width="560"
alt="Map of where more frequent PT service would lower the PT/car ratio most in the Poznań area"></p>

The model uses the predictors of `pc_drivers()`, a bisquare kernel and an adaptive bandwidth chosen by
AICc from 25 % of the origins upwards (neighbouring cells often share a stop, and smaller neighbourhoods
overfit). On the reference study's own data it reproduces the published local coefficients (correlation
0.97). Regions with fewer than 80 origins served by PT get no GWR.

## Validation

ptcompeteR reproduces the published Poznań case study, which used an address-level population
register, the national topographic database, the business register and detailed itineraries
(`dev/compare_paper.R`).

| | Package, paper's inputs | Package, automatic inputs | Published |
|---|---:|---:|---:|
| Median PT / car time | 70 / 28 min | 69 / 28 min | 69 / 28 min |
| Pairs: comparable / moderate / severe deficit | 1.9 / 16.5 / 81.6 % | 2.0 / 16.1 / 81.9 % | 2.1 / 16.0 / 81.9 % |
| Origin PT/car ratio, rank correlation with published | 0.94 | 0.90 | – |
| Residents in *unexplained car dominance* (share of the four classes) | 12 % | 15 % | 12 % |

The automatic-inputs run uses open population and job data with the paper's timetables; the table
classifies it as the paper does. By default the package also checks the timetables against the stops
mapped in OpenStreetMap: 22,400 residents live where the only nearby stops belong to operators missing
from them (municipal and coach lines around Poznań), and the map on the right shows them as
*no timetable data* (grey) rather than as "no nearby stop".

<p align="center"><img src="man/figures/README-poznan-comparison.png" width="900"
alt="Published typology for Poznań next to the package's typology from the paper's inputs and from automatic inputs"></p>

Results are only as good as the open timetables behind them, so every run checks its inputs
(`pc_coverage()`), labels them *good*, *partial* or *incomplete*, and says what to do when timetables
look incomplete. *Good* means at least 80 % of residents live within 1 km of a served stop, the car
reaches 95 %, and fewer than 10 % have no timetable data. On 20 randomly drawn cities of
150,000–500,000 residents, with no manual input, nine give *good* results and two *partial*; the
limiting factor is open timetable data, not the method.
Where a timetable is missing but OpenStreetMap maps the stops, those residents are counted under
*no timetable data* instead of high priority.

<details>
<summary>The 20 cities</summary>

| City | Country | Input data | Residents near a served stop | Car reaches | PT comparable (pairs) | Residents in high-priority areas | No timetable data |
|---|---|---|---:|---:|---:|---:|---:|
| Las Rozas de Madrid | Spain | good | 99 % | 100 % | 11.1 % | 8 % | 9 % |
| Lens | France | good | 99 % | 100 % | 0.3 % | 5 % | 1 % |
| Sintra | Portugal | good | 99 % | 100 % | 1.1 % | 5 % | 1 % |
| Magdeburg | Germany | good | 99 % | 100 % | 4.9 % | 9 % | 0.3 % |
| Stavanger | Norway | good | 99 % | 100 % | 19.6 % | 11 % | 0.1 % |
| Arnhem | Netherlands | good | 98 % | 100 % | 1.9 % | 4 % | 0.5 % |
| Haarlemmermeer | Netherlands | good | 98 % | 100 % | 0.4 % | 12 % | 2 % |
| Kaunas | Lithuania | good | 96 % | 98 % | 1.7 % | 22 % | 1 % |
| Cork | Ireland | good | 93 % | 100 % | 0.4 % | 29 % | 1 % |
| Oldenburg | Germany | partial | 85 % | 100 % | 1.4 % | 13 % | 15 % |
| Reims | France | partial | 75 % | 100 % | 2.1 % | 41 % | 4 % |
| Santander | Spain | incomplete | 59 % | 100 % | 3.5 % | 11 % | 51 % |
| Iași | Romania | incomplete | 37 % | 100 % | 1.2 % | 53 % | 5 % |
| Bytom | Poland | incomplete | 29 % | 100 % | 9.4 % | 2 % | 85 % |
| Bari | Italy | incomplete | 26 % | 100 % | 1.6 % | 13 % | 72 % |
| Caserta | Italy | incomplete | 25 % | 100 % | 22.1 % | 53 % | 18 % |
| Plzeň | Czechia | incomplete | 25 % | 100 % | 0.2 % | 26 % | 56 % |
| Braga | Portugal | incomplete | 8 % | 100 % | 0.3 % | 40 % | 52 % |
| Linköping | Sweden | no usable timetables | – | – | – | – | – |
| Debrecen | Hungary | no usable timetables | – | – | – | – | – |

- **Incomplete**: the regional buses around the city are missing (Plzeň, Braga, Bari, Iași), the city
  network is in no open catalogue (Bytom, Caserta), or it needs an API key (Santander). Most of the
  missing service shows as *no timetable data*; where OpenStreetMap maps few of the stops as well
  (Iași, Caserta), it still shows as high priority. Add the missing feed with
  `pc_run_city(..., extra_gtfs = "feed.zip")`; `pc_gtfs_hint()` says where to look.
- **Shared commuting areas**: Las Rozas de Madrid and Haarlemmermeer share their FUAs with Madrid and
  Amsterdam, so the municipalities nearer to those cities are left out; Las Rozas is analysed on its own.
- **Stavanger**: Eurostat's 2021 file links it to Trondheim's commuting area (and Bergen and Trondheim to
  each other's); the package checks that a city lies in its FUA and uses the one it lies in.
- **Linköping** and **Debrecen**: no open, current timetable in the catalogues.

</details>

## Your own data

Every step is its own function (`pc_area()`, `pc_population()`, `pc_workplaces()`, `pc_cells()`,
`pc_route()`, `pc_typology()`, `pc_drivers()`, `pc_gwr()`, …), and `pc_run()` chains them for any
boundary, OpenStreetMap file and timetables, inside or outside Europe. See `vignette("ptcompeteR")`.

To try every step after the routing without Java or downloads, use `livorno`, a complete run for
Livorno that ships with the package:

```r
o <- pc_typology(pc_origins(livorno$od, livorno$cells, livorno$area), livorno$stops)
pc_map(o, livorno$area, livorno$network)
```

## Citation

Please cite the paper that introduced the framework: `citation("ptcompeteR")`.

## License

MIT © ptcompeteR authors. The data keep their own licences: OpenStreetMap (ODbL), GHSL (CC BY 4.0),
Eurostat GISCO (© EuroGeographics for the administrative boundaries), GTFS feeds (per publisher).
