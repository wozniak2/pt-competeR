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
