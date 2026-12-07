#' Extract the OSM layers used for workplaces
#'
#' Converts the `points` and `multipolygons` layers of an OSM `.pbf` extract
#' (for example from Geofabrik) to GeoPackages clipped to the region, using
#' GDAL through sf. The tags needed later are kept in GDAL's `other_tags`
#' column. Files are named by a key of the `.pbf` and the area, so one `dir`
#' can serve many cities; existing files are reused.
#'
#' @param pbf Path to an OSM `.pbf` file covering the region.
#' @param area A [pc_area()] object.
#' @param dir Output folder.
#' @return A list with paths `points` and `multipolygons`.
#' @export
#' @examples
#' \dontrun{
#' pbf <- pc_osm_download(livorno$area)
#' osm <- pc_osm_layers(pbf, livorno$area, tempdir())
#' }
pc_osm_layers <- function(pbf, area, dir) {
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  bb <- as.character(pc_bbox_ll(area, buffer = 1000))
  key <- pc_key(pbf, area)
  out <- list()
  # keep only what pc_workplaces() reads: buildings and features with job-related tags
  like <- paste0("other_tags LIKE '%\"", c("shop", "office", "craft", "healthcare", "amenity", "tourism"), "\"=>%'", collapse = " OR ")
  where <- c(points = like, multipolygons = paste("building IS NOT NULL OR amenity IS NOT NULL OR", like))
  for (ly in c("points", "multipolygons")) {
    f <- file.path(dir, sprintf("osm_%s_%s.gpkg", ly, key))
    if (!file.exists(f)) {
      sf::gdal_utils("vectortranslate", pbf, f, quiet = TRUE,
                     options = c("-spat", bb, "-where", where[[ly]], "-f", "GPKG", "-nln", ly, "-overwrite", ly))
    }
    out[[ly]] <- f
  }
  out
}

#' Public transport stops mapped in OpenStreetMap
#'
#' Bus stops, tram stops, platforms and railway stations or halts from an OSM
#' extract, clipped to the region. [pc_typology()] compares them with the
#' timetable stops: a stop in OSM with no GTFS stop near it marks a place
#' where service probably exists but is missing from the timetables. Cached in
#' `dir`.
#'
#' @param pbf Path to an `.osm.pbf` file covering the region.
#' @param area A [pc_area()] object.
#' @param dir Output folder.
#' @return sf points (area CRS) with a column `type`: `"bus"`, `"tram"` or
#'   `"rail"`.
#' @export
#' @examples
#' \dontrun{
#' pbf <- pc_osm_download(livorno$area)
#' s <- pc_osm_stops(pbf, livorno$area, tempdir())
#' table(s$type)
#' }
pc_osm_stops <- function(pbf, area, dir) {
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  f <- file.path(dir, sprintf("osm_stops_%s.rds", pc_key(pbf, area)))
  if (file.exists(f)) return(readRDS(f))
  g <- tempfile(fileext = ".gpkg"); on.exit(unlink(g))
  tag <- function(k, v) sprintf("other_tags LIKE '%%\"%s\"=>\"%s\"%%'", k, v)
  where <- paste(c("highway = 'bus_stop'", tag("public_transport", "platform"), tag("public_transport", "stop_position"),
                   tag("railway", "tram_stop"), tag("railway", "station"), tag("railway", "halt")), collapse = " OR ")
  sf::gdal_utils("vectortranslate", pbf, g, quiet = TRUE,
                 options = c("-spat", as.character(pc_bbox_ll(area, buffer = 1000)), "-where", where,
                             "-nln", "points", "points"))
  x <- sf::st_read(g, quiet = TRUE)
  tags <- if (is.null(x$other_tags)) rep(NA_character_, nrow(x)) else x$other_tags
  rw <- pc_tag(tags, "railway")
  pt_off <- grepl("\"(disused|abandoned|construction|proposed)", tags) |
    pc_tag(tags, "railway") %in% c("disused", "abandoned") | pc_tag(tags, "usage") %in% c("tourism", "freight")
  type <- ifelse(rw %in% c("station", "halt") & !grepl("\"(subway|light_rail)\"=>\"yes\"", tags), "rail",
          ifelse(rw %in% "tram_stop" | grepl("\"tram\"=>\"yes\"", tags), "tram", "bus"))
  x <- sf::st_sf(type = type, geometry = sf::st_geometry(x))[!pt_off, ]
  x <- sf::st_transform(x, area$crs)
  x <- x[lengths(sf::st_intersects(x, sf::st_buffer(area$region, 1000))) > 0, ]
  pc_save_rds(x, f)
  x
}

#' Main transport network for map backgrounds
#'
#' Motorways, trunk and primary roads and railway lines (without sidings and
#' yards) from an OSM extract, clipped to the region and simplified, for use
#' as a background in [pc_map()]. Cached in `dir`.
#'
#' @param pbf Path to an `.osm.pbf` file covering the region.
#' @param area A [pc_area()] object.
#' @param dir Output folder.
#' @param tolerance Simplification tolerance in metres. Default `25`.
#' @return sf lines (area CRS) with a column `type`: `"motorway"` (motorways
#'   and trunk roads), `"primary"` or `"rail"`.
#' @export
#' @examples
#' # the network shipped with the example data
#' table(livorno$network$type)
#' \dontrun{
#' pbf <- pc_osm_download(livorno$area)
#' net <- pc_osm_network(pbf, livorno$area, tempdir())
#' }
pc_osm_network <- function(pbf, area, dir, tolerance = 25) {
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  f <- file.path(dir, sprintf("osm_network_%s.rds", pc_key(pbf, area)))
  if (file.exists(f)) return(readRDS(f))
  g <- tempfile(fileext = ".gpkg"); on.exit(unlink(g))
  where <- paste0("highway IN ('motorway','trunk','primary') OR ",
                  "(railway = 'rail' AND (other_tags IS NULL OR other_tags NOT LIKE '%\"service\"=>%'))")
  sf::gdal_utils("vectortranslate", pbf, g, quiet = TRUE,
                 options = c("-spat", as.character(pc_bbox_ll(area, buffer = 2000)), "-where", where, "-nln", "lines", "lines"))
  x <- sf::st_read(g, quiet = TRUE)
  type <- ifelse(!is.na(x$railway) & x$railway == "rail", "rail",
                 ifelse(x$highway %in% c("motorway", "trunk"), "motorway", "primary"))
  x <- sf::st_sf(type = type, geometry = sf::st_geometry(x))
  x <- sf::st_transform(x, area$crs)
  x <- suppressWarnings(sf::st_intersection(x, area$region))
  x <- sf::st_simplify(x, dTolerance = tolerance)
  x <- x[!sf::st_is_empty(x), ]
  pc_save_rds(x, f)
  x
}

# value of one key from GDAL's OSM hstore column `other_tags`
pc_tag <- function(tags, key) {
  tags[is.na(tags)] <- ""
  pat <- paste0('"', key, '"=>"')
  out <- rep(NA_character_, length(tags))
  hit <- grepl(pat, tags, fixed = TRUE)
  if (any(hit)) {
    rest <- substring(tags[hit], regexpr(pat, tags[hit], fixed = TRUE) + nchar(pat))
    out[hit] <- sub('".*$', "", rest)
  }
  out
}

# job-generating points of interest
pc_poi_amenity <- c("restaurant", "cafe", "fast_food", "bar", "pub", "bank", "pharmacy", "clinic", "hospital",
                    "doctors", "dentist", "school", "university", "college", "kindergarten", "post_office",
                    "townhall", "courthouse", "police", "fire_station", "library", "cinema", "theatre",
                    "marketplace", "veterinary", "community_centre", "car_repair", "fuel")
pc_poi_tourism <- c("hotel", "hostel", "guest_house", "museum")
# non-residential building types
pc_nonres_buildings <- c("commercial", "retail", "office", "industrial", "warehouse", "hospital", "school",
                         "university", "college", "public", "civic", "government", "kindergarten", "hotel",
                         "supermarket", "manufacture", "service", "train_station")

pc_is_poi <- function(d) {
  amen <- if ("amenity" %in% names(d)) d$amenity else pc_tag(d$other_tags, "amenity")
  !is.na(pc_tag(d$other_tags, "shop")) | !is.na(pc_tag(d$other_tags, "office")) |
    !is.na(pc_tag(d$other_tags, "craft")) | !is.na(pc_tag(d$other_tags, "healthcare")) |
    amen %in% pc_poi_amenity | pc_tag(d$other_tags, "tourism") %in% pc_poi_tourism
}
