# Shared inputs for the Poznan reproduction test (sourced by the other dev scripts).
# Run the dev scripts from the package root. Set these environment variables first:
#   PTC_PAPER_DATA  'data' folder of the Beyond Accessibility replication repository
#                   (GIS/poz.gpkg, GIS/full_boundary.gpkg, GIS/roads.pbf, GTFS/*.zip)
#   PTC_PAPER_REV   revision working folder of the paper (regression/regression_data.csv,
#                   outputs/origin_typology_HH.gpkg, outputs/origin_noPT.gpkg)
#   PTC_OSM_PBF     OSM extract with buildings and POIs (e.g. Geofabrik wielkopolskie-latest.osm.pbf)
#   PTC_RUNS        folder for run outputs and the shared input cache
#   JAVA_HOME       a JDK 21
options(java.parameters = "-Xmx16G")
suppressMessages({library(ptcompeteR); library(sf); library(data.table)})
env <- function(v) { x <- Sys.getenv(v); if (!nzchar(x)) stop("set the environment variable ", v); x }
repo <- env("PTC_PAPER_DATA"); rev <- env("PTC_PAPER_REV"); runs <- env("PTC_RUNS"); osm_pbf <- env("PTC_OSM_PBF")

area <- pc_area(core = st_read(file.path(repo, "GIS/poz.gpkg"), quiet = TRUE),
                region = st_set_crs(st_read(file.path(repo, "GIS/full_boundary.gpkg"), quiet = TRUE), 4326),
                centre = c(16.9252, 52.4064))
routing_pbf <- file.path(repo, "GIS/roads.pbf")                        # street network of the paper (Nov 2025)
gtfs        <- file.path(repo, "GTFS", c("ztm.zip", "kw.zip", "pkp_fixed.zip"))
departure   <- as.POSIXct("2025-11-27 07:00:00", tz = "Europe/Warsaw")
total_jobs  <- 371010
cache       <- file.path(runs, "cache")

# published results to compare with
paper <- list(
  reg = fread(file.path(rev, "regression/regression_data.csv")),
  hh  = st_read(file.path(rev, "outputs/origin_typology_HH.gpkg"), quiet = TRUE),
  nopt = st_read(file.path(rev, "outputs/origin_noPT.gpkg"), quiet = TRUE),
  classes = data.frame(priority = c("High priority - no nearby stop", "High priority - infrequent service",
                                    "Medium priority", "Unexplained car dominance"),
                       residents = c(16248, 12997, 1666, 4152)),
  pairs = c(pt_faster = 0.02, comparable = 2.1, moderate = 16.0, severe = 81.9),
  median_pt = 69, median_car = 28, moran = 0.661
)

# compare package origins with the paper's origin cells (nearest centroid within 150 m)
compare_to_paper <- function(origins, od) {
  p <- st_transform(st_as_sf(paper$reg, coords = c("from_lon", "from_lat"), crs = 4326), st_crs(origins))
  nn <- st_nearest_feature(p, origins)
  d <- as.numeric(st_distance(p, origins[nn, ], by_element = TRUE))
  m <- d <= 150 & !origins$no_pt[nn]
  r <- c(pearson = cor(p$tt_ratio[m], origins$ratio[nn][m]), spearman = cor(p$tt_ratio[m], origins$ratio[nn][m], method = "spearman"))
  hh_paper <- p$from_id %in% paper$hh$id
  hh_pkg <- origins$lisa[nn] == "High-High"
  # shares of the paper's four classes (the paper has no "No timetable data" class; reported apart)
  cls <- attr(origins, "summary"); gap <- cls[cls$priority == "No timetable data", ]
  cls <- cls[!cls$priority %in% c("Low priority", "No timetable data"), ]
  cls$pct <- round(100 * cls$residents / sum(cls$residents), 1)
  pc <- paper$classes; pc$pct_paper <- round(100 * pc$residents / sum(pc$residents), 1)
  ps <- pc_pair_summary(od)
  list(
    matched = c(paper_origins = nrow(p), matched_with_ratio = sum(m), pkg_origins = nrow(origins)),
    ratio_r = round(r, 3),
    hh = c(paper_hh_matched = sum(hh_paper & m), kept_as_hh_pct = round(100 * mean(hh_pkg[hh_paper & m]), 1),
           pkg_hh_that_are_paper_hh_pct = round(100 * mean(hh_paper[hh_pkg & m]), 1)),
    classes = merge(pc[, c("priority", "pct_paper")], cls[, c("priority", "cells", "residents", "pct")], by = "priority", all = TRUE),
    no_timetable_data = c(cells = sum(gap$cells), residents = sum(gap$residents)),
    pairs = data.frame(class = ps$class, pct_pkg = round(ps$pct_of_pt_pairs, 2), pct_paper = c(paper$pairs, NA)),
    medians = c(pt_pkg = attr(ps, "median_pt_min"), pt_paper = paper$median_pt,
                car_pkg = attr(ps, "median_car_min"), car_paper = paper$median_car),
    moran = c(pkg = unname(round(attr(origins, "moran")$estimate[1], 3)), paper = paper$moran)
  )
}
