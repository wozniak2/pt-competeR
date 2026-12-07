#' Find a city's core boundary and commuting region automatically
#'
#' **European cities** (EU, EFTA and candidate countries, about 700 cities):
#' the core is the city and the region its Functional Urban Area (FUA) from
#' the Eurostat Urban Audit 2021. Both are made of municipalities, and the FUA
#' is the city plus every municipality where at least 15% of employed
#' residents commute to it, measured from census data. For Poznan the
#' Eurostat FUA covers 96% of the 25-municipality region of the reference
#' study (overlap 0.87).
#'
#' **Elsewhere** (fallback): the core is the city's administrative boundary
#' from OpenStreetMap (Nominatim) and the region the GHSL Functional Urban
#' Area that contains it (modelled, about 9,000 cities worldwide), or the core
#' plus `fallback_buffer_km` if there is none.
#'
#' About 60 FUAs are shared by two or more Urban Audit cities (Groningen and
#' Assen, Amsterdam and Almere, the Ruhr). By default the region is then cut
#' to the chosen city's side (see `shared_fua`). Islands and other parts of
#' the city or region more than 5 km from the rest (e.g. Capraia and Gorgona,
#' which belong to Livorno) are dropped.
#'
#' For a boundary you trust more (an official metropolitan area), build the
#' area yourself with [pc_area()].
#'
#' @param city City name (accents optional), e.g. `"Poznan"`, `"Leipzig"`.
#' @param country Optional country name (English) to disambiguate.
#' @param cache_dir Folder for the boundary files, downloaded once (default
#'   [pc_cache_dir()]).
#' @param source `"auto"` (Eurostat, then GHSL), `"eurostat"` or `"ghsl"`. Default `"auto"`.
#' @param fallback_buffer_km Buffer around the core when no FUA is found. Default `20`.
#' @param shared_fua For an FUA shared by several Urban Audit cities:
#'   `"split"` (default) leaves out the other cities and the municipalities
#'   that are pulled more strongly to one of them (city residents / distance
#'   squared) than to the chosen city. Cities bordering the chosen one count
#'   as part of it, so continuous conurbations keep their whole FUA.
#'   `"whole"` keeps the FUA as published.
#' @return A [pc_area()] object with attributes `fua` (source, name, area,
#'   cities sharing the FUA), `country_code` (ISO 3166-1 alpha-2) and `name`.
#' @export
#' @examples
#' \dontrun{
#' area <- pc_find_city("Groningen")
#' area
#' }
pc_find_city <- function(city, country = NULL, cache_dir = pc_cache_dir(), source = c("auto", "eurostat", "ghsl"),
                         fallback_buffer_km = 20, shared_fua = c("split", "whole")) {
  source <- match.arg(source)
  shared_fua <- match.arg(shared_fua)
  if (source != "ghsl") {
    a <- pc_find_city_eurostat(city, country, cache_dir, shared_fua)
    if (!is.null(a)) return(a)
    if (source == "eurostat") stop("'", city, "' is not an Urban Audit city; try source = 'ghsl'")
    message("'", city, "' is not in the Eurostat Urban Audit; using OpenStreetMap + GHSL")
  }
  q <- paste(c(city, country), collapse = ", ")
  b <- pc_nominatim(q)
  core <- b$geometry
  fua <- pc_fua(cache_dir)
  cen <- sf::st_transform(sf::st_point_on_surface(sf::st_geometry(sf::st_transform(core, 3857))), sf::st_crs(fua))
  hit <- which(lengths(sf::st_intersects(fua, cen)) > 0)
  if (length(hit)) {
    region <- fua[hit[1], ]
    info <- data.frame(source = "GHSL", name = region$eFUA_name, country = region$Cntry_name, area_km2 = region$FUA_area,
                       pop_2015 = round(region$FUA_p_2015))
    message(sprintf("core: %s | region: FUA '%s' (%s), %s km2, %s residents (2015)",
                    b$name, info$name, info$country, format(info$area_km2, big.mark = ","),
                    format(info$pop_2015, big.mark = ",")))
  } else {
    region <- sf::st_buffer(sf::st_transform(core, pc_utm_crs(core)), fallback_buffer_km * 1000)
    info <- NULL
    message("no Functional Urban Area found; region = core + ", fallback_buffer_km, " km")
  }
  a <- pc_area(pc_main_parts(core), pc_main_parts(region))
  attr(a, "fua") <- info
  attr(a, "query") <- q
  attr(a, "country_code") <- b$country_code
  attr(a, "name") <- city
  a
}

# Eurostat Urban Audit 2021: city (category C) and its FUA; NULL if the city is not listed
pc_find_city_eurostat <- function(city, country, cache_dir, shared_fua = "split") {
  dir <- file.path(cache_dir, "eurostat"); dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  get <- function(f) {
    p <- file.path(dir, f)
    if (!file.exists(p) && !pc_download(paste0("https://gisco-services.ec.europa.eu/distribution/v2/urau/gpkg/", f), p)) {
      stop("could not download the Eurostat boundary file ", f)
    }
    sf::st_read(p, quiet = TRUE)
  }
  cities <- get("URAU_RG_100K_2021_4326_CITIES.gpkg")
  norm <- function(x) tolower(gsub("[^A-Za-z ]", "", iconv(x, "UTF-8", "ASCII//TRANSLIT")))
  cand <- cities[cities$URAU_CATG == "C", ]
  if (!is.null(country)) cand <- cand[which(norm(cand$SHRT_ENGL) == norm(country) | cand$CNTR_CODE == toupper(country)), ]
  hit <- cand[which(norm(cand$URAU_NAME) == norm(city)), ]
  if (!nrow(hit)) hit <- cand[which(startsWith(norm(cand$URAU_NAME), norm(city))), ]
  if (!nrow(hit)) return(NULL)
  if (nrow(hit) > 1) {
    message("several Urban Audit cities match '", city, "': ", paste(hit$URAU_NAME, hit$CNTR_CODE, collapse = "; "),
            " - using the first; pass `country` to choose")
    hit <- hit[1, ]
  }
  fuas <- get("URAU_RG_100K_2021_4326_FUA.gpkg")
  f <- fuas[fuas$URAU_CODE %in% hit$FUA_CODE, ]
  # the city's FUA code is wrong in a few entries (Norway 2021: Stavanger -> FUA Trondheim, Bergen ->
  # Stavanger, Trondheim -> Bergen), so check that the city lies in it and else take the FUA it lies in
  f <- pc_fua_of_city(hit, f, fuas)
  if (nrow(f)) hit$FUA_CODE <- f$URAU_CODE
  cc <- c(EL = "GR", UK = "GB")[hit$CNTR_CODE]; cc <- if (is.na(cc)) hit$CNTR_CODE else unname(cc)
  if (!nrow(f)) {
    message("no FUA for ", hit$URAU_NAME, "; region = city + 20 km")
    region <- sf::st_buffer(sf::st_transform(hit, pc_utm_crs(hit)), 20000)
    info <- NULL
  } else {
    region <- f
    km2 <- round(f$AREA_SQM)
    allc <- cities[cities$URAU_CATG == "C", ]
    others <- allc[which(allc$FUA_CODE == hit$FUA_CODE & allc$URAU_CODE != hit$URAU_CODE), ]
    if (nrow(others)) others <- others[pc_in_fua(others, f), ]   # only cities that lie in the FUA
    if (nrow(others) && shared_fua == "split") {
      s <- pc_split_fua(hit, f, others, cache_dir)
      if (!is.null(s) && length(s$dropped)) {
        region <- s$region; km2 <- s$km2
        message(sprintf("FUA shared with %s: %d of %d municipalities left out as nearer to %s (shared_fua = \"whole\" keeps them)",
                        paste(others$URAU_NAME, collapse = ", "), length(s$dropped), s$n,
                        if (nrow(others) == 1) "it" else "those cities"))
        if (s$kept_n <= 1) warning(hit$URAU_NAME, " is a secondary city of ", f$URAU_NAME, " and no other municipality is ",
                                   "nearer to it, so the region is the city alone; use the main city or shared_fua = \"whole\"",
                                   call. = FALSE)
      }
    }
    info <- data.frame(source = "Eurostat Urban Audit 2021", name = f$URAU_NAME, country = hit$SHRT_ENGL,
                       area_km2 = km2, city_km2 = round(hit$AREA_SQM),
                       shared_with = if (nrow(others)) paste(others$URAU_NAME, collapse = ", ") else NA_character_)
    message(sprintf("core: %s (%s, %s km2) | region: %s, %s km2 (Eurostat)", hit$URAU_NAME, hit$SHRT_ENGL,
                    format(round(hit$AREA_SQM), big.mark = ","), f$URAU_NAME, format(km2, big.mark = ",")))
  }
  # project before union: these boundaries are not always valid on the sphere
  old <- suppressMessages(sf::sf_use_s2(FALSE)); on.exit(suppressMessages(sf::sf_use_s2(old)))
  a <- pc_area(pc_main_parts(hit), pc_main_parts(region))
  attr(a, "fua") <- info
  attr(a, "query") <- paste(c(city, country), collapse = ", ")
  attr(a, "country_code") <- cc
  attr(a, "name") <- hit$URAU_NAME
  attr(a, "urau_code") <- hit$URAU_CODE
  a
}

# The FUA listed for a city if the city lies in it, else the FUA that contains the city (zero rows
# if none does). Planar test on a point inside the city: the boundaries are not always valid on the sphere.
pc_fua_of_city <- function(hit, f, fuas) {
  if (nrow(f) && pc_in_fua(hit, f)) return(f)
  old <- suppressMessages(sf::sf_use_s2(FALSE)); on.exit(suppressMessages(sf::sf_use_s2(old)))
  pt <- suppressMessages(suppressWarnings(sf::st_point_on_surface(sf::st_make_valid(sf::st_geometry(hit)))))
  cand <- fuas[suppressMessages(lengths(sf::st_intersects(sf::st_make_valid(fuas), pt))) > 0, ]
  if (!nrow(cand)) return(f)
  message(sprintf("Eurostat lists %s for %s, but the city lies in %s; using %s", if (nrow(f)) f$URAU_NAME[1] else "no FUA",
                  hit$URAU_NAME, cand$URAU_NAME[1], cand$URAU_NAME[1]))
  cand[1, ]
}

# does each city (rows of `cities`) lie in the FUA `f`? (a point inside the city, planar test)
pc_in_fua <- function(cities, f) {
  old <- suppressMessages(sf::sf_use_s2(FALSE)); on.exit(suppressMessages(sf::sf_use_s2(old)))
  pt <- suppressMessages(suppressWarnings(sf::st_point_on_surface(sf::st_make_valid(sf::st_geometry(cities)))))
  suppressMessages(lengths(sf::st_intersects(pt, sf::st_make_valid(sf::st_union(sf::st_geometry(f)))))) > 0
}

# Split an FUA shared by several Urban Audit cities: keep the municipalities whose
# strongest pull (city residents / distance^2, distance from the municipality to the
# city polygon, at least 2 km) is the chosen city or a smaller city bordering it; the
# FUA's largest city also keeps the smaller cities themselves.
# Returns list(region, km2, dropped, n), or NULL if municipalities are unavailable.
pc_split_fua <- function(hit, f, others, cache_dir) {
  old <- suppressMessages(sf::sf_use_s2(FALSE)); on.exit(suppressMessages(sf::sf_use_s2(old)))
  lau <- tryCatch(pc_lau_read(cache_dir, f), error = function(e) NULL)
  if (is.null(lau) || !nrow(lau)) return(NULL)
  crs <- pc_utm_crs(f)
  fg <- sf::st_transform(sf::st_geometry(f), crs)
  centres <- sf::st_transform(c(sf::st_geometry(hit), sf::st_geometry(others)), crs)
  lau <- sf::st_transform(lau, crs)
  p <- suppressWarnings(sf::st_point_on_surface(sf::st_geometry(lau)))
  inside <- lengths(sf::st_intersects(p, fg)) > 0
  lau <- lau[inside, ]; p <- p[inside]
  if (nrow(lau) < 2) return(NULL)
  d <- matrix(as.numeric(sf::st_distance(p, centres)) / 1000, length(p))
  # city size: residents of the municipalities inside each city (area if unknown)
  mass <- vapply(seq_along(centres), function(j) {
    sum(lau$POP_2021[lengths(sf::st_intersects(p, centres[j])) > 0], na.rm = TRUE)
  }, numeric(1))
  if (any(!is.finite(mass) | mass <= 0)) mass <- as.numeric(sf::st_area(centres))
  pull <- apply(d, 1, function(r) which.max(mass / pmax(r, 2)^2))
  own_city <- apply(d, 1, function(r) which(r == 0)[1])  # a city's own municipalities stay with it
  pull[!is.na(own_city)] <- own_city[!is.na(own_city)]
  # smaller cities bordering the chosen one count as part of it (conurbations)
  border <- as.numeric(sf::st_distance(centres[1], centres[-1])) < 1000
  own <- c(1, 1 + which(border & mass[-1] <= mass[1]))
  keep <- pull %in% own
  # the FUA's largest city also keeps the smaller cities themselves (Eurostat joins
  # cities that exchange >= 15% of commuters), but not the municipalities they pull
  if (mass[1] >= max(mass)) keep <- keep | lengths(sf::st_intersects(p, centres[-1])) > 0
  if (!any(keep)) return(NULL)
  list(region = sf::st_union(sf::st_make_valid(c(sf::st_geometry(lau)[keep], centres[1]))),
       km2 = round(sum(lau$AREA_KM2[keep])), dropped = lau$LAU_NAME[!keep], n = nrow(lau), kept_n = sum(keep))
}

# Remove consecutive ring vertices closer than `tol` (projected units): left by
# dissolving municipalities, they are invalid on the sphere once back in degrees
pc_drop_close_vertices <- function(g, tol = 0.01) {
  ring <- function(m) {
    keep <- c(TRUE, sqrt(rowSums(diff(m[, 1:2, drop = FALSE])^2)) >= tol)
    m <- m[keep, , drop = FALSE]
    if (any(m[1, 1:2] != m[nrow(m), 1:2])) m <- rbind(m, m[1, ])
    m
  }
  poly <- function(p) {
    rings <- lapply(unclass(p), ring)
    rings <- rings[vapply(rings, nrow, integer(1)) >= 4]
    if (length(rings)) sf::st_polygon(rings) else NULL
  }
  out <- lapply(g, function(x) {
    if (inherits(x, "POLYGON")) return(poly(x))
    if (inherits(x, "MULTIPOLYGON")) {
      ps <- Filter(Negate(is.null), lapply(unclass(x), function(p) poly(sf::st_polygon(p))))
      return(sf::st_multipolygon(lapply(ps, unclass)))
    }
    x
  })
  sf::st_make_valid(sf::st_sfc(Filter(Negate(is.null), out), crs = sf::st_crs(g)))
}

# Eurostat LAU 2021 municipalities intersecting the bounding box of `x`
pc_lau_read <- function(cache_dir, x) {
  dir <- file.path(cache_dir, "eurostat"); dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  f <- file.path(dir, "LAU_RG_01M_2021_4326.gpkg")
  if (!file.exists(f) && !pc_download("https://gisco-services.ec.europa.eu/distribution/v2/lau/gpkg/LAU_RG_01M_2021_4326.gpkg", f)) {
    stop("could not download the Eurostat municipal boundaries")
  }
  bb <- sf::st_as_text(sf::st_as_sfc(sf::st_bbox(sf::st_transform(sf::st_geometry(x), 4326))))
  sf::st_make_valid(sf::st_read(f, wkt_filter = bb, quiet = TRUE))
}

# Main part of a boundary: polygons less than `gap_km` apart are grouped and the
# group with the largest area is kept (drops offshore islands and far exclaves).
pc_main_parts <- function(x, gap_km = 5) {
  g <- sf::st_geometry(x)
  crs0 <- sf::st_crs(g)
  if (isTRUE(sf::st_is_longlat(g))) g <- sf::st_transform(g, pc_utm_crs(g))
  parts <- sf::st_cast(sf::st_union(sf::st_make_valid(g)), "POLYGON")
  if (length(parts) < 2) return(x)
  nb <- sf::st_is_within_distance(parts, parts, gap_km * 1000)
  grp <- seq_along(parts)
  repeat {  # connected components: propagate the smallest label
    new <- vapply(nb, function(i) min(grp[i]), integer(1))
    if (identical(new, grp)) break
    grp <- new
  }
  if (length(unique(grp)) == 1) return(x)
  area <- tapply(as.numeric(sf::st_area(parts)), grp, sum)
  main <- as.integer(names(area)[which.max(area)])
  sf::st_transform(sf::st_union(parts[grp == main]), crs0)
}

#' Jobs in a European city from the Eurostat Urban Audit
#'
#' Latest value of "total employment/jobs (workplace based)" (`urb_clma`,
#' indicator `EC2020V`) for an Urban Audit city.
#'
#' @param urau_code Urban Audit city code, e.g. `"PL005C"` (set by
#'   [pc_find_city()] as attribute `urau_code`).
#' @return Number of jobs with attribute `year`, or `NULL` if not available.
#' @export
#' @examples
#' \dontrun{
#' pc_eurostat_jobs("PL005C")   # Poznan
#' }
pc_eurostat_jobs <- function(urau_code) {
  r <- tryCatch(httr::GET("https://ec.europa.eu/eurostat/api/dissemination/statistics/1.0/data/urb_clma",
                          query = list(cities = urau_code, indic_ur = "EC2020V", format = "JSON", lang = "EN")),
                error = function(e) NULL)
  if (is.null(r) || httr::status_code(r) != 200) return(NULL)
  js <- jsonlite::fromJSON(httr::content(r, as = "text", encoding = "UTF-8"), simplifyVector = FALSE)
  if (!length(js$value)) return(NULL)
  i <- max(as.integer(names(js$value)))
  years <- js$dimension$time$category$index
  yr <- names(years)[unlist(years) == i]
  structure(round(js$value[[as.character(i)]]), year = yr)
}

# Nominatim search: administrative boundary polygon and ISO country code of the best match
pc_nominatim <- function(q) {
  r <- httr::GET("https://nominatim.openstreetmap.org/search",
                 query = list(q = q, format = "jsonv2", polygon_geojson = 1, addressdetails = 1, limit = 10),
                 httr::user_agent("ptcompeteR R package (https://github.com/wozniak2/pt-competeR)"))
  httr::stop_for_status(r)
  js <- jsonlite::fromJSON(httr::content(r, as = "text", encoding = "UTF-8"), simplifyVector = FALSE)
  ok <- vapply(js, function(x) x$geojson$type %in% c("Polygon", "MultiPolygon"), logical(1))
  js <- js[ok]
  if (!length(js)) stop("OpenStreetMap has no boundary polygon for '", q, "'")
  type <- vapply(js, function(x) if (is.null(x$addresstype)) "" else x$addresstype, character(1))
  pick <- which(type %in% c("city", "town", "municipality"))
  x <- js[[if (length(pick)) pick[1] else 1]]
  g <- sf::st_read(jsonlite::toJSON(x$geojson, auto_unbox = TRUE, digits = NA), quiet = TRUE)
  list(geometry = sf::st_make_valid(sf::st_geometry(g)), name = x$display_name,
       country_code = toupper(x$address$country_code))
}

# GHSL Functional Urban Areas (global, Mollweide)
pc_fua <- function(cache_dir) {
  dir <- file.path(cache_dir, "ghs")
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  gp <- file.path(dir, "GHS_FUA_UCDB2015_GLOBE_R2019A_54009_1K_V1_0.gpkg")
  if (!file.exists(gp)) {
    url <- paste0("https://jeodpp.jrc.ec.europa.eu/ftp/jrc-opendata/GHSL/GHS_FUA_UCDB2015_GLOBE_R2019A/V1-0/",
                  "GHS_FUA_UCDB2015_GLOBE_R2019A_54009_1K_V1_0.zip")
    zf <- file.path(dir, basename(url))
    if (!pc_download(url, zf)) stop("could not download the GHSL Functional Urban Areas")
    tmp <- tempfile("fua", tmpdir = dir)   # unzipped aside, so an interrupted unzip leaves no gpkg
    utils::unzip(zf, files = basename(gp), exdir = tmp)
    ok <- pc_move(file.path(tmp, basename(gp)), gp)
    unlink(c(zf, tmp), recursive = TRUE)
    if (!ok) stop("could not write ", gp)
  }
  sf::st_read(gp, quiet = TRUE)
}

#' Download the OpenStreetMap extract covering the region
#'
#' Two ways to cover the region are compared and the smaller download is
#' taken: the smallest Geofabrik extract that contains the whole region, or
#' the set of smaller extracts (states, provinces) that together cover it. A
#' set of extracts is clipped and merged with osmium, so a city on a state
#' border (Leipzig: Saxony + Saxony-Anhalt) does not need a whole-country file.
#'
#' @param area A [pc_area()] object.
#' @param cache_dir Cache folder (default [pc_cache_dir()]).
#' @param max_gb Largest total download accepted. Default `2`.
#' @return Path to the `.osm.pbf` file, clipped to the region when osmium is
#'   available (see [pc_osm_clip()]).
#' @export
#' @examples
#' \dontrun{
#' pbf <- pc_osm_download(livorno$area)
#' }
pc_osm_download <- function(area, cache_dir = pc_cache_dir(), max_gb = 2) {
  dir <- file.path(cache_dir, "osm"); dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  reg <- sf::st_transform(sf::st_sf(geometry = area$region), 4326)
  m <- osmextract::oe_match(reg, provider = "geofabrik", quiet = TRUE)
  parts <- pc_geofabrik_cover(reg)
  get <- function(url, size) {
    f <- file.path(dir, paste0("geofabrik_", basename(url)))
    if (!file.exists(f)) {
      message(sprintf("downloading %s (%.0f MB)", url, size / 1e6))
      if (!pc_download(url, f)) stop("could not download ", url)
    }
    f
  }
  osmium <- pc_osmium()
  smaller <- !is.null(parts) && sum(parts$pbf_file_size) < m$file_size
  if (smaller && nrow(parts) == 1) return(pc_osm_clip(get(parts$pbf[1], parts$pbf_file_size[1]), area, dir))
  if (smaller && nrow(parts) > 1 && !nzchar(osmium)) {
    message(sprintf("the region is covered by %d smaller extracts (%s, %.0f MB in all) instead of %s (%.0f MB); ",
                    nrow(parts), paste(parts$id, collapse = ", "), sum(parts$pbf_file_size) / 1e6, basename(m$url), m$file_size / 1e6),
            "install osmium to combine them (see ?pc_osm_clip)")
  }
  if (smaller && nrow(parts) > 1 && nzchar(osmium)) {
    if (sum(parts$pbf_file_size) > max_gb * 1e9) stop("the OSM extracts covering the region exceed max_gb")
    out <- file.path(dir, sprintf("clip_%s.osm.pbf", pc_key(paste(parts$id, collapse = "+"), area)))
    if (file.exists(out)) return(out)
    message("region spans ", nrow(parts), " Geofabrik extracts: ", paste(parts$id, collapse = ", "))
    clips <- vapply(seq_len(nrow(parts)), function(i) pc_osm_clip(get(parts$pbf[i], parts$pbf_file_size[i]), area, dir),
                    character(1))
    pc_write_atomic(out, function(p) {
      st <- system2(osmium, c("merge", "--overwrite", "-o", shQuote(p), shQuote(clips)), stdout = FALSE, stderr = FALSE)
      if (st != 0) stop("osmium merge failed")
    })
    message(sprintf("OSM merged and clipped: %.0f MB", file.size(out) / 1e6))
    return(out)
  }
  if (m$file_size > max_gb * 1e9) {
    stop(sprintf("the smallest Geofabrik extract covering the region is %s (%.1f GB); ", basename(m$url), m$file_size / 1e9),
         if (!nzchar(osmium)) "install osmium (see pc_osm_clip()) to combine smaller extracts, " else "",
         "pass a smaller file as `pbf`, or raise `max_gb`")
  }
  pc_osm_clip(get(m$url, m$file_size), area, dir)
}

# smallest set of Geofabrik extracts at one level that covers the region (NULL if none)
pc_geofabrik_cover <- function(reg) {
  z <- osmextract::geofabrik_zones
  z <- z[!is.na(z$pbf) & !is.na(z$pbf_file_size), ]
  old <- suppressMessages(sf::sf_use_s2(FALSE)); on.exit(suppressMessages(sf::sf_use_s2(old)))
  suppressWarnings(suppressMessages({
    r <- sf::st_union(sf::st_transform(sf::st_geometry(reg), 4326))
    hit <- z[lengths(sf::st_intersects(z, r)) > 0, ]
    # areas in metres (planar areas in degrees would need lwgeom)
    crs <- pc_utm_crs(r)
    r <- sf::st_transform(r, crs)
    hit <- sf::st_make_valid(sf::st_transform(hit, crs))
    ar <- as.numeric(sf::st_area(r))
    # first only zones without subregions in the region (osmextract lists England and its counties
    # at the same level), then all zones, finest level first
    leaf <- !hit$id %in% hit$parent
    for (pass in c(TRUE, FALSE)) for (lv in sort(unique(hit$level), decreasing = TRUE)) {
      s <- hit[hit$level == lv & (leaf | !pass), ]
      if (!nrow(s)) next
      share <- as.numeric(sf::st_area(sf::st_intersection(sf::st_geometry(s), r))) / ar
      s <- s[order(-share), ]
      # greedy: add zones by the share of the region they cover until it is covered
      # (Geofabrik outlines are buffered across borders, so neighbours overlap slightly)
      for (k in seq_len(nrow(s))) {
        cov <- as.numeric(sf::st_area(sf::st_intersection(sf::st_union(sf::st_geometry(s[1:k, ])), r))) / ar
        if (cov > 0.995) return(sf::st_drop_geometry(s[1:k, ])[, c("id", "pbf", "pbf_file_size")])
      }
    }
  }))
  NULL
}

# path of the osmium executable ("" if not found)
pc_osmium <- function() {
  o <- Sys.getenv("PTCOMPETER_OSMIUM", unset = Sys.which("osmium"))
  if (nzchar(o) && file.exists(o)) o else ""
}

#' Clip an OSM extract to the region
#'
#' Cuts the `.pbf` to the region's bounding box (plus `buffer_km`) with the
#' osmium command-line tool, keeping complete ways, so that the r5r network
#' and the OSM layers are built from the region only. osmium is found through
#' the `PTCOMPETER_OSMIUM` environment variable or the `PATH` (install it e.g.
#' with `conda install -c conda-forge osmium-tool`). Without osmium the
#' unclipped file is returned with a warning; everything still works, only
#' slower and with more memory.
#'
#' @param pbf Path to an `.osm.pbf` file.
#' @param area A [pc_area()] object.
#' @param dir Output folder.
#' @param buffer_km Buffer around the region (keeps roads just outside it). Default `5`.
#' @return Path to the clipped (or original) `.pbf`.
#' @export
#' @examples
#' \dontrun{
#' pbf <- pc_osm_download(livorno$area)   # already clipped when osmium is found
#' clipped <- pc_osm_clip(pbf, livorno$area)
#' }
pc_osm_clip <- function(pbf, area, dir = dirname(pbf), buffer_km = 5) {
  out <- file.path(dir, sprintf("clip_%s.osm.pbf", pc_key(pbf, area)))
  if (file.exists(out)) return(out)
  osmium <- pc_osmium()
  if (!nzchar(osmium)) {
    warning("osmium not found: the OSM extract is used unclipped (slower network build); ",
            "set PTCOMPETER_OSMIUM to the osmium executable to clip it")
    return(pbf)
  }
  bb <- pc_bbox_ll(area, buffer = buffer_km * 1000)
  ok <- tryCatch(pc_write_atomic(out, function(p) {
    st <- system2(osmium, c("extract", "-b", paste(round(bb, 5), collapse = ","), "-s", "complete_ways",
                            "--overwrite", "-o", shQuote(p), shQuote(pbf)), stdout = FALSE, stderr = FALSE)
    if (st != 0) stop("osmium extract failed")
  }), error = function(e) NULL)
  if (is.null(ok)) { warning("osmium extract failed; using the unclipped file"); return(pbf) }
  message(sprintf("OSM clipped to the region: %.0f MB -> %.0f MB", file.size(pbf) / 1e6, file.size(out) / 1e6))
  out
}

#' Find and download the GTFS feeds serving the region
#'
#' Searches the Mobility Database catalogue for GTFS feeds of the city's
#' country whose coverage overlaps the region, skips deprecated and inactive
#' feeds and feeds covering a very large area (whole-country aggregates of big
#' countries, continental coaches), downloads the latest version of the rest,
#' and keeps those with at least `min_stops` stops inside the region and at
#' least `min_share` of the stops of the best-covering feed. Feeds much larger
#' than the region (national feeds) are clipped to the trips that serve the
#' region (trips with a stop in the region are kept whole), so r5r does not load a whole country's timetable.
#'
#' @param area A [pc_area()] object (from [pc_find_city()], which sets the
#'   country code).
#' @param cache_dir Cache folder (default [pc_cache_dir()]).
#' @param countries ISO 3166-1 alpha-2 codes of the feeds considered (default:
#'   the city's country; add neighbours for border regions).
#' @param max_feed_area Largest feed bounding box kept, in square degrees. Default `500`.
#' @param min_stops,min_share Minimum stops inside the region, absolute and as
#'   a share of the best-covering feed. Feeds with rail routes need only 2
#'   stations in the region. Defaults: `min_stops = 10`, `min_share = 0.02`.
#' @param min_core_density If the kept feeds have fewer stops per km2 in the
#'   core city than this, the city's own transit is missing (for example a
#'   regional feed is no longer published) and national feeds of the country
#'   (up to 5,000 square degrees) are added and clipped. Default `2`.
#' @param exclude Optional Mobility Database ids to skip.
#' @param max_age_days Re-download cached feeds older than this. Default `14`.
#' @param shift_outdated When the only timetable of the core city's own network
#'   is outdated (its publisher's link gave no current one), use its last timetable,
#'   moved forward by whole weeks into the period of the current feeds (days of
#'   the week kept), with a warning. `FALSE` drops it instead. Default `TRUE`.
#' @return A data.frame of kept feeds with `id`, `provider`, `stops_in_region`,
#'   service period `from`/`to`, `path` (clipped where needed) and `shifted`
#'   (an outdated timetable moved forward, see `shift_outdated`).
#' @details Feeds are downloaded from the publisher's own link where it is
#'   open (the current timetable), else from the catalogue's copy. Feeds that
#'   never run at the same time as the main feed (the one with most stops in
#'   the region) are dropped. For French regions the national access point
#'   transport.data.gouv.fr is searched as well ([pc_tdg_candidates()]).
#' @export
#' @examples
#' \dontrun{
#' feeds <- pc_find_gtfs(livorno$area)
#' feeds
#' }
pc_find_gtfs <- function(area, cache_dir = pc_cache_dir(), countries = attr(area, "country_code"),
                         max_feed_area = 500, min_stops = 10, min_share = 0.02, min_core_density = 2,
                         exclude = NULL, max_age_days = 14, shift_outdated = TRUE) {
  dir <- file.path(cache_dir, "gtfs"); dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  cat_f <- file.path(dir, "mobility_database_sources.csv")
  if (!file.exists(cat_f) || difftime(Sys.time(), file.mtime(cat_f), units = "days") > 7) {
    ok <- pc_download("https://storage.googleapis.com/storage/v1/b/mdb-csv/o/sources.csv?alt=media", cat_f)
    if (!ok && !file.exists(cat_f)) stop("could not download the Mobility Database catalogue")
  }
  m <- data.table::fread(cat_f, encoding = "UTF-8")
  bb <- pc_bbox_ll(area)
  m <- m[m$data_type == "gtfs" & !m$status %in% c("deprecated", "inactive") & (nzchar(m$urls.latest) | nzchar(m$urls.direct_download))]
  if (!is.null(countries)) m <- m[location.country_code %in% countries]
  m <- m[!mdb_source_id %in% exclude]
  overlap <- m$location.bounding_box.minimum_longitude <= bb[3] & m$location.bounding_box.maximum_longitude >= bb[1] &
    m$location.bounding_box.minimum_latitude <= bb[4] & m$location.bounding_box.maximum_latitude >= bb[2]
  # some feeds have no coverage box in the catalogue: take those named after the city
  city <- attr(area, "name", exact = TRUE)
  norm <- function(x) tolower(gsub("[^A-Za-z]", "", iconv(x, "UTF-8", "ASCII//TRANSLIT")))
  named <- if (!is.null(city) && nzchar(norm(city))) {
    is.na(overlap) & (grepl(norm(city), norm(m$location.municipality), fixed = TRUE) |
                        grepl(norm(city), norm(m$provider), fixed = TRUE))
  } else rep(FALSE, nrow(m))
  m <- m[which(overlap | named)]
  m[, feed_area := (location.bounding_box.maximum_longitude - location.bounding_box.minimum_longitude) *
                   (location.bounding_box.maximum_latitude - location.bounding_box.minimum_latitude)]
  m[is.na(feed_area), feed_area := 0]
  # national access points and the European data portal list many networks the catalogue misses
  nat <- pc_national_candidates(area, cache_dir, countries)
  if (nrow(nat)) m <- data.table::rbindlist(list(m, nat), fill = TRUE)
  reg <- sf::st_transform(area$region, 4326)
  core <- sf::st_transform(area$core, 4326)
  core_km2 <- as.numeric(sf::st_area(area$core)) / 1e6
  reg_area <- (bb[3] - bb[1]) * (bb[4] - bb[2])
  dl <- function(url, f) {                   # a feed counts only if it is a readable zip
    ok <- pc_download(url, f, timeout = 1800) &&
      tryCatch(length(utils::unzip(f, list = TRUE)$Name) > 0, error = function(e) FALSE)
    if (!ok) unlink(f)
    ok
  }
  scan <- function(mm) {
    out <- list()
    for (i in seq_len(nrow(mm))) {
      f <- file.path(dir, sprintf("mdb_%s.zip", mm$mdb_source_id[i]))
      if (file.exists(f) && difftime(Sys.time(), file.mtime(f), units = "days") > max_age_days) unlink(f)
      if (!file.exists(f)) {
        message("downloading GTFS: ", substr(mm$provider[i], 1, 70))
        # the publisher's own link serves the current timetable; the catalogue's copy can be months old
        direct <- mm$urls.direct_download[i]
        open <- is.na(mm$urls.authentication_type[i]) || mm$urls.authentication_type[i] %in% c(0, "0", "")
        ok <- nzchar(direct) && open && dl(direct, f)
        if (!ok && !(nzchar(mm$urls.latest[i]) && dl(mm$urls.latest[i], f))) {
          if (!open) {
            info <- mm$urls.authentication_info[i]
            message("  needs an API key: ", mm$provider[i], if (nzchar(info)) paste0(" (", info, ")") else "",
                    "; download it yourself and pass it with `extra_gtfs =`")
          } else message("  not available: ", mm$provider[i])
          next
        }
      }
      st <- tryCatch(pc_gtfs_read(f, "stops", select = list(stops = c("stop_lat", "stop_lon")))$stops, error = function(e) NULL)
      if (is.null(st) || !nrow(st)) next
      st <- st[!is.na(suppressWarnings(as.numeric(st$stop_lon)))]
      p <- sf::st_as_sf(st, coords = c("stop_lon", "stop_lat"), crs = 4326)
      inside <- lengths(sf::st_intersects(p, reg)) > 0
      n <- sum(inside)
      n_core <- sum(lengths(sf::st_intersects(p[inside, ], core)) > 0)
      rt <- tryCatch(pc_gtfs_read(f, "routes", select = list(routes = "route_type"))$routes$route_type, error = function(e) NULL)
      rail <- any(suppressWarnings(as.integer(rt)) %in% c(1:2, 100:199, 400:405))
      # signature of the stops in the region, to drop catalogue entries pointing to the same data
      sig <- if (n) unname(tools::md5sum(textConnection_file(sort(paste(st$stop_lat[inside], st$stop_lon[inside]))))) else ""
      # the feed's real extent from its stops (catalogue boxes are missing or wrong for some feeds)
      lon <- as.numeric(st$stop_lon); lat <- as.numeric(st$stop_lat)
      ext <- diff(stats::quantile(lon, c(0.01, 0.99), na.rm = TRUE)) * diff(stats::quantile(lat, c(0.01, 0.99), na.rm = TRUE))
      out[[length(out) + 1]] <- data.frame(id = mm$mdb_source_id[i], provider = mm$provider[i], stops_in_region = n,
                                           stops_in_core = n_core, rail = rail, feed_area = max(mm$feed_area[i], unname(ext), na.rm = TRUE),
                                           path = f, sig = sig)
    }
    do.call(rbind, out)
  }
  small <- m[feed_area <= max_feed_area]
  if (!nrow(m)) stop("no open GTFS feed was found for this region (searched: Mobility Database, national access points, data.europa.eu); ", pc_gtfs_hint(countries[1]), call. = FALSE)
  res <- if (nrow(small)) scan(small) else NULL
  # the core city's own transit must be there: if current regional feeds leave it nearly empty
  # (an outdated feed does not count, it is dropped below), add national feeds
  in_core <- if (is.null(res)) 0L else {
    to <- vapply(res$path, function(p) pc_gtfs_range(p)[2], numeric(1))
    sum(res$stops_in_core[is.na(to) | to >= as.numeric(Sys.Date() - 30)])
  }
  if (in_core < min_core_density * core_km2) {
    big_feeds <- m[feed_area > max_feed_area & feed_area <= 5000]
    if (nrow(big_feeds)) {
      message(sprintf("current regional feeds have %d stops in the core city (%.0f km2); adding national feeds",
                      in_core, core_km2))
      res <- rbind(res, scan(big_feeds))
    }
  }
  if (is.null(res) || !nrow(res)) stop("no usable GTFS feed was found for this region (searched: Mobility Database, national access points, data.europa.eu); ", pc_gtfs_hint(countries[1]), call. = FALSE)
  # rail feeds have few stations in a region but carry the fastest links, so 2 stations are enough
  res <- res[res$stops_in_region >= max(min_stops, min_share * max(res$stops_in_region)) |
               (res$rail & res$stops_in_region >= 2), ]
  dup <- duplicated(res$sig)
  if (any(dup)) message("dropped duplicate feed(s): ", paste(res$provider[dup], collapse = ", "))
  res <- res[!dup, ]
  res$sig <- NULL
  if (!nrow(res)) stop("no feed found has ", min_stops, " stops in the region; ", pc_gtfs_hint(countries[1]), call. = FALSE)
  # service period of each feed
  rg <- t(vapply(res$path, pc_gtfs_range, numeric(2)))
  res$from <- as.Date(rg[, 1], origin = "1970-01-01"); res$to <- as.Date(rg[, 2], origin = "1970-01-01")
  # outdated feeds (ended more than a month ago) are dropped when current ones exist
  current <- !is.na(res$to) & res$to >= Sys.Date() - 30
  if (any(current) && any(!current & !is.na(res$to))) {
    old <- !current & !is.na(res$to)
    # an outdated feed that served more of the core city than all current ones together was the
    # city's own network: its publisher's link did not give a current timetable (e.g. it refuses
    # scripts). Its last timetable is used instead, moved forward by whole weeks (days of the week
    # kept) into the period of the current feeds; the user can add the current one by hand.
    res$shifted <- FALSE
    lost <- which(old & res$stops_in_core > sum(res$stops_in_core[!old]))
    if (length(lost)) {
      lost <- lost[order(-res$stops_in_core[lost])]
      u <- m$urls.direct_download[match(res$id[lost], m$mdb_source_id)]
      u <- unique(u[!is.na(u) & nzchar(u)])
      where <- if (length(u)) paste0(" from ", paste(u, collapse = " or ")) else paste0(" (", pc_gtfs_hint(countries[1]), ")")
      # the most recent of the outdated timetables of that network
      near <- lost[res$stops_in_core[lost] >= 0.5 * res$stops_in_core[lost[1]]]
      i <- near[which.max(res$to[near])]
      if (shift_outdated) {
        lo <- max(c(res$from[!old], Sys.Date()), na.rm = TRUE)
        hi <- suppressWarnings(min(res$to[!old], na.rm = TRUE))
        target <- if (is.finite(hi) && hi >= lo) min(lo + 7, hi) else lo + 7
        wk <- max(1, ceiling(as.numeric(target - res$to[i]) / 7))
        ended <- res$to[i]
        res$path[i] <- pc_gtfs_shift(res$path[i], 7 * wk, dir)
        res$from[i] <- res$from[i] + 7 * wk; res$to[i] <- res$to[i] + 7 * wk
        res$shifted[i] <- TRUE
        old[i] <- FALSE
        warning(sprintf(paste0("no current timetable of %s, the city's own network, could be downloaded (the latest found ended %s). ",
                               "Its last timetable is used, moved forward by %d weeks with the days of the week kept; service may ",
                               "have changed since. For exact results download the current GTFS in a browser%s and pass it with ",
                               "`extra_gtfs =`."), res$provider[i], ended, wk, where), call. = FALSE)
        res$provider[i] <- sprintf("%s (timetable ended %s, moved %d weeks)", res$provider[i], ended, wk)
      } else {
        warning(sprintf(paste0("the city's own network is missing: the timetable found for %s (%d stops in the core city) ended %s. ",
                               "Download the current GTFS in a browser%s and pass it with `extra_gtfs =`; until then most residents ",
                               "will appear to have no PT."), res$provider[i], res$stops_in_core[i], res$to[i], where), call. = FALSE)
      }
    }
    if (any(old)) message("dropped outdated feed(s): ", paste(sprintf("%s (ended %s)", res$provider[old], res$to[old]), collapse = ", "))
    res <- res[!old, ]
  } else if (!any(current)) {
    warning("all GTFS feeds found for this region are outdated (latest service ends ", max(res$to, na.rm = TRUE),
            "); results describe that timetable", call. = FALSE)
  }
  # drop feeds that never run at the same time as the main feed (most stops in the region); never the main one
  main <- which.max(res$stops_in_region)
  keep <- is.na(res$from) | is.na(res$from[main]) | (res$from <= res$to[main] & res$to >= res$from[main])
  keep[main] <- TRUE
  if (any(!keep)) message("dropped feed(s) not running when ", res$provider[main], " runs: ",
                          paste(sprintf("%s (%s to %s)", res$provider[!keep], res$from[!keep], res$to[!keep]), collapse = ", "))
  res <- res[keep, ]
  if (is.null(res$shifted)) res$shifted <- rep(FALSE, nrow(res))
  # clip national feeds to the region; also rewrite feeds with non-standard dates (YYYY-MM-DD)
  big <- res$feed_area > 10 * reg_area | vapply(res$path, pc_gtfs_dashed_dates, logical(1))
  for (i in which(big)) res$path[i] <- pc_gtfs_clip(res$path[i], area, dir)
  message("GTFS feeds kept:\n", paste(sprintf("  %s (%d stops in region, %s to %s%s)", res$provider, res$stops_in_region,
                                              res$from, res$to, ifelse(big, ", clipped", "")), collapse = "\n"))
  res
}

# Candidate feeds beyond the Mobility Database, in the layout pc_find_gtfs() uses:
# France: transport.data.gouv.fr; Lithuania: the national feed of visimarsrutai.lt;
# all other EU countries: GTFS datasets of the European data portal that name the city or a
# municipality of its commuting area.
pc_national_candidates <- function(area, cache_dir, countries) {
  out <- list()
  safe <- function(label, expr) tryCatch(expr, error = function(e) {
    message(label, " lookup failed: ", conditionMessage(e)); NULL })
  if ("FR" %in% countries) out$fr <- safe("transport.data.gouv.fr", pc_tdg_candidates(area, cache_dir))
  if ("LT" %in% countries) {
    out$lt <- data.table::data.table(mdb_source_id = "lt_visimarsrutai", provider = "Lithuania, all operators (visimarsrutai.lt)",
                                     urls.direct_download = "https://www.visimarsrutai.lt/gtfs/gtfs_all.zip", urls.latest = "",
                                     urls.authentication_type = 0L, urls.authentication_info = "", feed_area = 60,
                                     location.country_code = "LT")
  }
  eu <- setdiff(intersect(countries, pc_eu_countries), "FR")
  if (length(eu)) out$edp <- safe("data.europa.eu", pc_edp_candidates(area, cache_dir, eu))
  out <- Filter(function(x) !is.null(x) && nrow(x), out)
  if (length(out)) data.table::rbindlist(out, fill = TRUE) else data.table::data.table()
}

#' Where to find timetables by hand
#'
#' Where a country publishes its public transport timetables (national
#' access point or open-data portal), for when the automatic search finds
#' none or too few.
#'
#' @param country ISO 3166-1 alpha-2 code.
#' @return A character string.
#' @export
#' @examples
#' pc_gtfs_hint("IT")
pc_gtfs_hint <- function(country) {
  nap <- c(AT = "https://www.mobilitaetsverbuende.at", BE = "https://transportdata.be", CH = "https://opentransportdata.swiss",
           CZ = "https://data.gov.cz (search 'GTFS'; also the city operator's website)", DE = "https://gtfs.de",
           DK = "https://www.rejseplanen.dk (Rejseplanen Labs)", EE = "https://peatus.ee/gtfs/", ES = "https://nap.transportes.gob.es",
           FI = "https://finap.fi", FR = "https://transport.data.gouv.fr", IE = "https://www.transportforireland.ie",
           IT = "https://www.dati.gov.it (search 'GTFS'; regional portals)", LT = "https://www.visimarsrutai.lt/gtfs/",
           NL = "https://gtfs.ovapi.nl", NO = "https://developer.entur.org", PL = "https://dane.gov.pl (and the city operator's website)",
           PT = "https://dados.gov.pt", RO = "https://data.gov.ro", SE = "https://www.trafiklab.se (free API key)")
  where <- if (!is.null(country) && country %in% names(nap)) nap[[country]] else "the national access point for transport data"
  paste0("look for the GTFS of the city's buses and trams at ", where,
         ", at https://data.europa.eu (search 'GTFS'), or on the operator's website, and pass the files with `extra_gtfs =` ",
         "(added to what was found) or `gtfs =` (used instead)")
}

# EU and EFTA countries harvested by the European data portal (ISO 3166-1 alpha-2)
pc_eu_countries <- c("AT", "BE", "BG", "HR", "CY", "CZ", "DK", "EE", "FI", "FR", "DE", "GR", "HU", "IE", "IT", "LV", "LT",
                     "LU", "MT", "NL", "PL", "PT", "RO", "SK", "SI", "ES", "SE", "NO", "IS", "LI", "CH")

#' GTFS datasets for a region from the European data portal
#'
#' data.europa.eu harvests the national open-data portals of EU and EFTA
#' countries. All datasets of the country that mention GTFS are listed (once
#' a week), and those whose title, description, keywords or publisher name
#' the city or a municipality of its commuting area (as a whole word) are
#' returned with their downloadable files, skipping real-time feeds and
#' single GTFS tables. Every candidate is still checked by [pc_find_gtfs()]
#' for stops inside the region and for current service.
#'
#' @param area A [pc_area()] object.
#' @param cache_dir Cache folder (default [pc_cache_dir()]).
#' @param countries ISO 3166-1 alpha-2 codes.
#' @param max_candidates Most files downloaded. Default `8`.
#' @return A data.table of candidate feeds in the layout [pc_find_gtfs()] uses.
#' @export
#' @examples
#' \dontrun{
#' pc_edp_candidates(livorno$area)
#' }
pc_edp_candidates <- function(area, cache_dir = pc_cache_dir(), countries = attr(area, "country_code"),
                              max_candidates = 8) {
  dir <- file.path(cache_dir, "gtfs"); dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  norm <- function(x) tolower(iconv(paste(unlist(x), collapse = " "), "UTF-8", "ASCII//TRANSLIT"))
  # names to look for: the city and the municipalities of the commuting area (not too short, not generic)
  lau <- tryCatch(pc_lau(area, cache_dir)$LAU_NAME, error = function(e) character(0))
  generic <- c("miasto", "gmina", "comune", "municipio", "mesto", "obec", "stadt", "gemeinde", "savivaldybe", "rajono",
               "miesto", "kommune", "kommun", "concelho", "municipiul", "orasul")
  words <- unique(c(attr(area, "name", exact = TRUE), unlist(strsplit(lau, "[ ,/()-]+"))))
  words <- words[nchar(words) >= 5]
  wn <- unique(tolower(iconv(words, "UTF-8", "ASCII//TRANSLIT")))
  wn <- setdiff(wn[!is.na(wn)], generic)
  city <- tolower(iconv(attr(area, "name", exact = TRUE), "UTF-8", "ASCII//TRANSLIT"))
  rows <- list()
  for (cc in tolower(countries)) {
    f <- file.path(dir, sprintf("edp_gtfs_%s.rds", cc))
    if (file.exists(f) && difftime(Sys.time(), file.mtime(f), units = "days") <= 7) {
      ds <- readRDS(f)
    } else {
      ds <- list(); page <- 0
      repeat {
        r <- httr::GET("https://data.europa.eu/api/hub/search/search",
                       query = list(q = "gtfs", filter = "dataset", limit = 100, page = page, facets = paste0('{"country":["', cc, '"]}')))
        if (httr::status_code(r) != 200) break
        js <- jsonlite::fromJSON(httr::content(r, as = "text", encoding = "UTF-8"), simplifyVector = FALSE)
        res <- js$result$results
        if (!length(res)) break
        ds <- c(ds, res); page <- page + 1
        if (length(ds) >= js$result$count || page >= 20) break
      }
      ds <- Filter(function(d) grepl("gtfs", norm(list(d$title, d$description, d$keywords, d$distributions))), ds)
      pc_save_rds(ds, f)
    }
    for (d in ds) {
      txt <- paste0(" ", gsub("[^a-z0-9]+", " ", norm(list(d$title, d$description, d$keywords, d$publisher))), " ")
      hit <- wn[vapply(wn, function(w) grepl(paste0(" ", w, " "), txt, fixed = TRUE), logical(1))]
      if (!length(hit)) next
      urls <- unique(unlist(lapply(d$distributions, function(z) c(unlist(z$download_url), unlist(z$access_url)))))
      bad <- "realtime|real-time|gtfs-rt|gtfsrt|_rt[._]|vehicle|trip_update|tripupdate|alert|\\.pb$|api/views|rows\\.|explore/dataset|\\.(csv|json|xml|geojson|txt|html?)($|\\?)|drive\\.google|github\\.com/[^/]+/[^/]+$"
      urls <- urls[!grepl(bad, tolower(urls))]
      urls <- urls[grepl("\\.zip($|\\?)|gtfs|google_transit|/download", tolower(urls))]
      if (!length(urls)) next
      title <- unlist(d$title); title <- if (length(title)) title[[if ("en" %in% names(title)) "en" else 1]] else "dataset"
      for (u in utils::head(urls, 2)) {
        rows[[length(rows) + 1]] <- data.table::data.table(
          mdb_source_id = paste0("edp_", substr(unname(tools::md5sum(textConnection_file(u))), 1, 10)),
          provider = paste0(substr(title, 1, 60), " (data.europa.eu)"), urls.direct_download = u, urls.latest = "",
          urls.authentication_type = 0L, urls.authentication_info = "", feed_area = 0,
          location.country_code = toupper(cc), score = (city %in% hit) * 10 + length(hit))
      }
    }
  }
  if (!length(rows)) return(data.table::data.table())
  out <- data.table::rbindlist(rows)
  out <- out[!duplicated(out$urls.direct_download)]
  out <- out[order(-out$score)][seq_len(min(.N, max_candidates))]
  out[, score := NULL]
  message(sprintf("data.europa.eu: %d candidate GTFS file(s) name the city or its municipalities", nrow(out)))
  out
}
utils::globalVariables("score")

#' GTFS feeds for a French region from transport.data.gouv.fr
#'
#' France's national access point publishes the timetables of every
#' transport authority (a legal obligation since the 2019 mobility law),
#' which makes it far more complete for French cities than the international
#' Mobility Database. Datasets declare their coverage as INSEE codes of
#' communes, groupings of communes (EPCI), departements, regions or the whole
#' country; the communes of the region (Eurostat LAU, whose ids are INSEE
#' codes) are linked to their EPCI and region through geo.api.gouv.fr, and
#' every current GTFS resource covering any of them is returned. School
#' networks ("reseau scolaire"), mostly reserved for pupils, are left out.
#'
#' @param area A [pc_area()] object in France.
#' @param cache_dir Cache folder (default [pc_cache_dir()]).
#' @return A data.table of candidate feeds in the layout [pc_find_gtfs()]
#'   uses (empty if none).
#' @export
#' @examples
#' \dontrun{
#' area <- pc_find_city("Reims")
#' pc_tdg_candidates(area)
#' }
pc_tdg_candidates <- function(area, cache_dir = pc_cache_dir()) {
  dir <- file.path(cache_dir, "gtfs"); dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  cat_f <- file.path(dir, "transport_data_gouv_datasets.json")
  if (!file.exists(cat_f) || difftime(Sys.time(), file.mtime(cat_f), units = "days") > 3) {
    if (!pc_download("https://transport.data.gouv.fr/api/datasets", cat_f) && !file.exists(cat_f)) {
      warning("transport.data.gouv.fr is not reachable; French feeds come from the Mobility Database only", call. = FALSE)
      return(data.table::data.table())
    }
  }
  # communes of the region and the EPCI, departements and regions they belong to
  com <- as.character(pc_lau(area, cache_dir)$LAU_ID)
  dep <- unique(ifelse(substr(com, 1, 2) == "97", substr(com, 1, 3), substr(com, 1, 2)))
  geo <- data.table::rbindlist(lapply(dep, function(d) {
    r <- tryCatch(httr::GET(sprintf("https://geo.api.gouv.fr/departements/%s/communes", d),
                            query = list(fields = "code,codeEpci,codeRegion", format = "json")), error = function(e) NULL)
    if (is.null(r) || httr::status_code(r) != 200) return(NULL)
    data.table::as.data.table(jsonlite::fromJSON(httr::content(r, as = "text", encoding = "UTF-8")))
  }), fill = TRUE)
  geo <- geo[geo$code %in% com]
  codes <- list(commune = com, epci = unique(stats::na.omit(geo$codeEpci)), departement = dep,
                region = unique(stats::na.omit(geo$codeRegion)), pays = "FR")
  js <- jsonlite::fromJSON(cat_f, simplifyVector = FALSE)
  level_area <- c(commune = 0.2, epci = 0.5, departement = 6, region = 30, pays = 1000)   # rough size in square degrees
  out <- list()
  for (x in js) {
    if (!identical(x$type, "public-transit")) next
    # school networks are mostly reserved for pupils: not an option for commuters
    if (grepl("scolaire", x$title, ignore.case = TRUE)) next
    hit <- vapply(x$covered_area, function(a) !is.null(a$type) && !is.null(a$insee) && a$type %in% names(codes) &&
                    a$insee %in% codes[[a$type]], logical(1))
    if (!any(hit)) next
    lev <- vapply(x$covered_area[hit], function(a) a$type, character(1))
    for (r in x$resources) {
      if (!identical(r$format, "GTFS") || !isTRUE(r$is_available)) next
      end <- if (!is.null(r$metadata$end_date)) as.Date(r$metadata$end_date) else NA
      if (!is.na(end) && end < Sys.Date() - 30) next
      out[[length(out) + 1]] <- data.table::data.table(
        mdb_source_id = paste0("tdg", r$id), provider = paste0(x$title, " (transport.data.gouv.fr)"),
        urls.direct_download = r$url, urls.latest = "", urls.authentication_type = 0L, urls.authentication_info = "",
        feed_area = max(level_area[lev]), location.country_code = "FR")
    }
  }
  res <- data.table::rbindlist(out)
  if (nrow(res)) message(sprintf("transport.data.gouv.fr: %d GTFS resources cover the region", nrow(res)))
  res
}

# does the feed write dates as YYYY-MM-DD instead of the GTFS YYYYMMDD?
pc_gtfs_dashed_dates <- function(path) {
  src <- tempfile("gtfsd"); dir.create(src); on.exit(unlink(src, recursive = TRUE))
  have <- utils::unzip(path, list = TRUE)$Name
  f <- have[basename(have) %in% c("calendar.txt", "calendar_dates.txt")]
  if (!length(f)) return(FALSE)
  utils::unzip(path, files = f, exdir = src, junkpaths = TRUE)
  any(vapply(list.files(src, full.names = TRUE), function(x) {
    d <- data.table::fread(x, nrows = 5, colClasses = "character")
    any(grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", unlist(d[, intersect(c("start_date", "end_date", "date"), names(d)), with = FALSE])))
  }, logical(1)))
}

# first and last service day of a feed (calendar + added calendar_dates), as numeric Dates
pc_gtfs_range <- function(path) {
  t <- tryCatch(pc_gtfs_read(path, c("calendar", "calendar_dates")), error = function(e) NULL)
  d <- function(x) as.numeric(as.Date(gsub("-", "", as.character(x), fixed = TRUE), "%Y%m%d"))
  r <- c(NA_real_, NA_real_)
  if (!is.null(t$calendar) && nrow(t$calendar)) r <- range(c(r, d(t$calendar$start_date), d(t$calendar$end_date)), na.rm = TRUE)
  if (!is.null(t$calendar_dates) && nrow(t$calendar_dates)) {
    a <- d(t$calendar_dates$date[t$calendar_dates$exception_type == "1"])
    if (length(a)) r <- range(c(r, a), na.rm = TRUE)
  }
  if (all(is.infinite(r))) r <- c(NA_real_, NA_real_)
  r
}

# move every service date of a feed forward by `days` (a multiple of 7 keeps the days of the week)
pc_gtfs_shift <- function(path, days, dir) {
  out <- file.path(normalizePath(dir, winslash = "/"), sprintf("shift_%s_%d.zip", pc_key(path), days))
  if (file.exists(out)) return(out)
  src <- tempfile("gtfss"); dir.create(src); on.exit(unlink(src, recursive = TRUE))
  utils::unzip(path, exdir = src, junkpaths = TRUE)
  mv <- function(v) {
    d <- as.Date(gsub("-", "", v, fixed = TRUE), "%Y%m%d")
    ifelse(is.na(d), v, format(d + days, "%Y%m%d"))
  }
  cols <- list(calendar = c("start_date", "end_date"), calendar_dates = "date", feed_info = c("feed_start_date", "feed_end_date"))
  for (t in names(cols)) {
    ft <- file.path(src, paste0(t, ".txt"))
    if (!file.exists(ft)) next
    d <- data.table::fread(ft, colClasses = "character", encoding = "UTF-8")
    for (cl in intersect(cols[[t]], names(d))) data.table::set(d, j = cl, value = mv(d[[cl]]))
    data.table::fwrite(d, ft)
  }
  pc_zip_dir(src, out)
  out
}

# TRUE when most stops of a feed lie within 100 m of the stops of other feeds (e.g. the user's own
# current timetable of the same network)
pc_superseded <- function(path, others) {
  if (!length(others)) return(FALSE)
  pts <- function(f) {
    st <- tryCatch(pc_gtfs_read(f, "stops", select = list(stops = c("stop_lat", "stop_lon")))$stops, error = function(e) NULL)
    if (is.null(st)) return(NULL)
    st <- st[!is.na(suppressWarnings(as.numeric(st$stop_lon))) & !is.na(suppressWarnings(as.numeric(st$stop_lat)))]
    sf::st_as_sf(st, coords = c("stop_lon", "stop_lat"), crs = 4326)
  }
  a <- pts(path); b <- do.call(rbind, lapply(others, pts))
  if (is.null(a) || is.null(b) || !nrow(a) || !nrow(b)) return(FALSE)
  crs <- pc_utm_crs(a)
  mean(lengths(sf::st_is_within_distance(sf::st_transform(a, crs), sf::st_transform(b, crs), 100)) > 0) > 0.5
}

# write lines to a temporary file and return its path (for md5 signatures)
textConnection_file <- function(x) {
  f <- tempfile(); writeLines(x, f); f
}

# keep only the trips of a large feed that serve the region (+10 km)
# Lean clip with data.table: trips with at least one stop in the region (+10 km) are kept whole,
# with their stops, routes, agencies and services; shapes are dropped (r5r does not need them).
pc_gtfs_clip <- function(path, area, dir) {
  out <- file.path(dir, sprintf("clip_%s.zip", pc_key(path, area)))
  if (file.exists(out)) return(out)
  src <- tempfile("gtfs"); dir.create(src); on.exit(unlink(src, recursive = TRUE))
  utils::unzip(path, exdir = src, junkpaths = TRUE)
  rd <- function(t) { f <- file.path(src, paste0(t, ".txt")); if (file.exists(f)) data.table::fread(f, colClasses = "character", encoding = "UTF-8") else NULL }
  wr <- function(x, t) if (!is.null(x)) data.table::fwrite(x, file.path(src, paste0(t, ".txt")))
  stops <- rd("stops")
  reg <- sf::st_transform(sf::st_buffer(area$region, 10000), 4326)
  ok <- !is.na(suppressWarnings(as.numeric(stops$stop_lon)))
  p <- sf::st_as_sf(stops[ok], coords = c("stop_lon", "stop_lat"), crs = 4326, remove = FALSE)
  in_ids <- p$stop_id[lengths(sf::st_intersects(p, reg)) > 0]
  stf <- file.path(src, "stop_times.txt")
  keep_cols <- intersect(c("trip_id", "arrival_time", "departure_time", "stop_id", "stop_sequence", "pickup_type",
                           "drop_off_type", "timepoint"), names(data.table::fread(stf, nrows = 0)))
  st <- data.table::fread(stf, select = keep_cols, colClasses = "character", encoding = "UTF-8")
  trips_in <- unique(st$trip_id[st$stop_id %in% in_ids])
  st <- st[trip_id %in% trips_in]
  trips <- rd("trips"); trips <- trips[trip_id %in% trips_in]
  if ("shape_id" %in% names(trips)) trips[, shape_id := ""]
  used <- unique(st$stop_id)
  if ("parent_station" %in% names(stops)) used <- union(used, stops$parent_station[stops$stop_id %in% used])
  stops <- stops[stop_id %in% used]
  routes <- rd("routes"); routes <- routes[route_id %in% trips$route_id]
  cal <- rd("calendar"); if (!is.null(cal)) cal <- cal[service_id %in% trips$service_id]
  cd <- rd("calendar_dates"); if (!is.null(cd)) cd <- cd[service_id %in% trips$service_id]
  # GTFS dates are YYYYMMDD; some publishers write YYYY-MM-DD, which r5r rejects
  if (!is.null(cal)) cal[, `:=`(start_date = gsub("-", "", start_date, fixed = TRUE), end_date = gsub("-", "", end_date, fixed = TRUE))]
  if (!is.null(cd)) cd[, date := gsub("-", "", date, fixed = TRUE)]
  tr <- rd("transfers"); if (!is.null(tr) && all(c("from_stop_id", "to_stop_id") %in% names(tr))) tr <- tr[from_stop_id %in% used & to_stop_id %in% used]
  fq <- rd("frequencies"); if (!is.null(fq)) fq <- fq[trip_id %in% trips_in]
  unlink(list.files(src, full.names = TRUE))
  wr(stops, "stops"); wr(st, "stop_times"); wr(trips, "trips"); wr(routes, "routes"); wr(cal, "calendar")
  wr(cd, "calendar_dates"); wr(tr, "transfers"); wr(fq, "frequencies")
  ag <- utils::unzip(path, files = grep("agency.txt$", utils::unzip(path, list = TRUE)$Name, value = TRUE), exdir = src, junkpaths = TRUE)
  # zip() works from inside `root`, so the archive needs an absolute path
  out <- file.path(normalizePath(dir, winslash = "/"), basename(out))
  pc_zip_dir(src, out)
  out
}
utils::globalVariables(c("shape_id", "parent_station", "from_stop_id", "to_stop_id", "start_date", "end_date"))
utils::globalVariables("location.country_code")
utils::globalVariables(c("feed_area", "location.bounding_box.maximum_longitude", "location.bounding_box.minimum_longitude",
                         "location.bounding_box.maximum_latitude", "location.bounding_box.minimum_latitude", "mdb_source_id"))

#' Choose a routing day on which all feeds run
#'
#' Looks for the period that all feeds cover (starting today if today is in
#' it), counts the trips running on each Tuesday, Wednesday and Thursday of
#' its first `days` days across all feeds, and returns the day with the most
#' trips: a typical working day, not a holiday or a gap between feed
#' versions. Routing on a past date is fine as long as the feeds cover it.
#'
#' @param gtfs GTFS `.zip` files.
#' @param from First day considered (default: today, or the start of the
#'   common period if that is later or today is past it).
#' @param days Number of days searched. Default `42`.
#' @return A Date, with attribute `trips` (trips per feed on that day).
#' @export
#' @examples
#' # a one-feed example: weekday service in January 2027
#' f <- file.path(tempdir(), "feed"); dir.create(f, showWarnings = FALSE)
#' writeLines(c(paste0("service_id,monday,tuesday,wednesday,thursday,friday,saturday,sunday,",
#'                    "start_date,end_date"),
#'              "wk,1,1,1,1,1,0,0,20270104,20270129"), file.path(f, "calendar.txt"))
#' writeLines("service_id,date,exception_type", file.path(f, "calendar_dates.txt"))
#' writeLines(c("route_id,service_id,trip_id", "r,wk,t1"), file.path(f, "trips.txt"))
#' pc_pick_date(f, from = as.Date("2027-01-04"))
pc_pick_date <- function(gtfs, from = NULL, days = 42) {
  if (is.null(from)) {
    rg <- vapply(gtfs, pc_gtfs_range, numeric(2))
    lo <- as.Date(max(rg[1, ], na.rm = TRUE), origin = "1970-01-01")
    hi <- as.Date(min(rg[2, ], na.rm = TRUE), origin = "1970-01-01")
    if (lo > hi) {                       # no common period: use the main (first) feed's period
      lo <- as.Date(rg[1, 1], origin = "1970-01-01"); hi <- as.Date(rg[2, 1], origin = "1970-01-01")
      warning("the feeds have no common service period; searching within the first feed's period")
    }
    from <- if (Sys.Date() >= lo && Sys.Date() <= hi) Sys.Date() else lo
    days <- min(days, as.numeric(hi - from) + 1)
  }
  cand <- seq(as.Date(from), by = "day", length.out = max(days, 1))
  cand <- cand[as.POSIXlt(cand)$wday %in% 2:4]
  tabs <- lapply(gtfs, function(g) pc_gtfs_read(g, c("trips", "calendar", "calendar_dates"),
                                                select = list(trips = c("trip_id", "service_id"))))
  n <- sapply(cand, function(d) vapply(tabs, function(t) {
    act <- pc_active_services(t$calendar, t$calendar_dates, d)
    sum(t$trips$service_id %in% act)
  }, numeric(1)))
  n <- matrix(n, nrow = length(gtfs))
  covered <- colSums(n > 0)
  best <- which(covered == max(covered))
  best <- best[which.max(colSums(n)[best])]
  d <- cand[best]
  if (covered[best] < length(gtfs)) warning(length(gtfs) - covered[best], " feed(s) have no service on ", d)
  attr(d, "trips") <- stats::setNames(n[, best], basename(gtfs))
  d
}

#' Estimate the jobs in the core city
#'
#' Fallback when no official number is available: `jobs_per_resident` times
#' the residents of the core city (GHS-POP). European core cities hold about
#' 0.6-0.8 jobs per resident (Eurostat Urban Audit: Poznan 0.65, Leipzig 0.59,
#' Groningen 0.70). Only the job cutoff in [pc_cells()] depends on the
#' absolute number; ratios and the typology use relative weights.
#'
#' @param grid Grid with `pop` (see [pc_population()]).
#' @param working_age_share The share used in [pc_population()] (to recover
#'   total residents). Default `0.55`.
#' @param jobs_per_resident Jobs per resident of the core city. Default `0.7`.
#' @return Number of jobs.
#' @export
#' @examples
#' g <- data.frame(pop = c(550, 550, 1100), in_core = c(TRUE, TRUE, FALSE))
#' pc_estimate_jobs(g)
pc_estimate_jobs <- function(grid, working_age_share = 0.55, jobs_per_resident = 0.7) {
  round(jobs_per_resident * sum(grid$pop[grid$in_core]) / working_age_share)
}

#' Run the whole workflow for a city by name
#'
#' Finds the core and region ([pc_find_city()]), downloads the OSM extract
#' ([pc_osm_download()]) and the GTFS feeds ([pc_find_gtfs()]), picks a
#' routing day ([pc_pick_date()]), estimates jobs if `total_jobs` is not given
#' ([pc_estimate_jobs()]), and calls [pc_run()]. Every input can be overridden.
#'
#' @param city,country City to analyse (see [pc_find_city()]).
#' @param dir Output folder (default: a folder named after the city in
#'   [pc_runs_dir()]).
#' @param cache_dir Cache for downloads, shared by all cities (default
#'   [pc_cache_dir()]; see [pc_cache_info()] and [pc_cache_clear()]).
#' @param area,pbf,gtfs,departure,total_jobs Optional overrides of the
#'   automatic inputs.
#' @param extra_gtfs GTFS `.zip` files of your own, added to the feeds found
#'   automatically (for example the city operator's feed when the catalogues
#'   miss it; see [pc_gtfs_hint()]). Use `gtfs` instead to replace them.
#' @param time Departure time of day. Default `"07:00:00"`.
#' @param congestion Car peak factors for [pc_congestion()]. Default `"auto"`:
#'   measured for the city with TomTom ([pc_congestion_tomtom()]) when a TomTom
#'   API key is set ([pc_tomtom_key()]; the free tier is enough), otherwise
#'   the distance-band factors measured with TomTom for Poznan's 07:00 peak
#'   (x0.99-1.25), a moderate European morning peak. Pass `"tomtom"`, your own
#'   factors, a single number, or `NULL` for free-flow car times.
#' @param refresh A repeat run of a city reuses the timetables, routing day and
#'   number of jobs of its previous run (saved in `dir`), so its results come
#'   from the saved steps in seconds. `TRUE` looks for current timetables and
#'   a new routing day instead (the city is then routed again). The previous
#'   inputs are also replaced when their files are gone or no longer run on
#'   the routing day. Default `FALSE`.
#' @param ... Further arguments to [pc_run()] (e.g. `cells_args`).
#' @return The [pc_run()] result, with the inputs used in `$inputs`.
#' @export
#' @examples
#' \dontrun{
#' # needs Java 21; a first run takes a few minutes
#' res <- pc_run_city("Livorno")
#' res
#' pc_map(res)
#' pc_map_gwr(res)
#' }
pc_run_city <- function(city, country = NULL, dir = NULL, cache_dir = pc_cache_dir(), area = NULL, pbf = NULL,
                        gtfs = NULL, extra_gtfs = NULL, departure = NULL, total_jobs = NULL, time = "07:00:00",
                        congestion = "auto", refresh = FALSE, ...) {
  started <- Sys.time()
  if (is.null(dir)) dir <- file.path(pc_runs_dir(), gsub("[^A-Za-z0-9]+", "_", iconv(city, to = "ASCII//TRANSLIT")))
  # absolute paths: some steps (zip, Java) do not run from the R working directory
  dir.create(cache_dir, showWarnings = FALSE, recursive = TRUE)
  cache_dir <- normalizePath(cache_dir, winslash = "/")
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  dir <- normalizePath(dir, winslash = "/")
  cli::cli_rule(left = paste("ptcompeteR \u2014", city))
  jv <- pc_java_version()
  if (is.na(jv) || jv != 21) {   # r5r accepts Java 21 only
    cli::cli_alert_warning(paste(if (is.na(jv)) "Java not found" else paste("Java", jv, "found"),
                                 "- the routing (r5r) needs Java 21 (JDK) exactly and would fail after the downloads;",
                                 "install JDK 21, e.g. from https://adoptium.net, and set JAVA_HOME to it"))
  }
  cli::cli_alert_info("a first run takes a few minutes (more when a country's map and timetables are downloaded for the first time); a repeat run takes seconds")
  cli::cli_alert_info("results: {.path {dir}}")
  cli::cli_alert_info("downloads: {.path {cache_dir}} (see pc_cache_info())")
  if (is.null(area)) {
    s <- pc_step("Finding the city and its commuting area (Eurostat)")
    area <- pc_find_city(city, country, cache_dir)
    pc_step_done(s)
  }
  if (is.null(pbf)) {
    s <- pc_step("Street map (OpenStreetMap)")
    pbf <- pc_osm_download(area, cache_dir)
    pc_step_done(s)
  }
  # a repeat run reuses the inputs of the previous one, so nothing has to be routed again
  prev_f <- file.path(dir, "run_inputs.rds")
  prev <- if (!refresh && is.null(gtfs) && is.null(departure) && file.exists(prev_f)) readRDS(prev_f) else NULL
  if (!is.null(prev) && !(identical(prev$extra_gtfs, extra_gtfs) && identical(prev$time, time) &&
                          pc_feeds_run_on(prev$gtfs, prev$departure))) prev <- NULL
  if (!is.null(prev)) {
    gtfs <- prev$gtfs; departure <- prev$departure
    if (is.null(total_jobs)) total_jobs <- prev$total_jobs
    cli::cli_alert_info(paste0("reusing the timetables and routing day of the previous run (", format(departure, "%d %b %Y %H:%M"),
                               "); refresh = TRUE looks for current timetables"))
    extra_gtfs <- NULL
  }
  s <- pc_step("Timetables (GTFS)")
  if (is.null(gtfs)) {
    found <- if (is.null(extra_gtfs)) pc_find_gtfs(area, cache_dir) else
      tryCatch(pc_find_gtfs(area, cache_dir), error = function(e) { message(conditionMessage(e)); NULL })
    if (!is.null(found) && !is.null(extra_gtfs) && isTRUE(any(found$shifted))) {
      drop <- found$shifted & vapply(found$path, pc_superseded, logical(1), others = extra_gtfs)
      if (any(drop)) message("your timetables replace the older one used for: ", paste(found$provider[drop], collapse = ", "))
      found <- found[!drop, ]
    }
    gtfs <- c(found$path, extra_gtfs)
  } else gtfs <- c(gtfs, extra_gtfs)
  pc_step_done(s)
  s <- pc_step("Routing day and jobs in the city")
  if (is.null(departure)) {
    d <- pc_pick_date(gtfs)
    departure <- as.POSIXct(paste(d, time))
    message("routing day: ", format(d, "%A %d %B %Y"), " at ", time)
  }
  if (is.null(total_jobs) && !is.null(attr(area, "urau_code"))) {
    total_jobs <- pc_eurostat_jobs(attr(area, "urau_code"))
    if (!is.null(total_jobs)) message("jobs in the core (Eurostat, ", attr(total_jobs, "year"), "): ",
                                      format(as.numeric(total_jobs), big.mark = ","))
  }
  if (is.null(total_jobs)) {
    g <- pc_population(pc_grid(area), pc_ghsl_download(area, "pop", file.path(cache_dir, "ghs")))
    total_jobs <- pc_estimate_jobs(g)
    message("jobs in the core (estimated from residents): ", format(total_jobs, big.mark = ","))
  }
  total_jobs <- as.numeric(total_jobs)
  pc_step_done(s)
  res <- pc_run(area, dir = dir, pbf = pbf, gtfs = gtfs, departure = departure, total_jobs = total_jobs,
                cache_dir = cache_dir, congestion = congestion, started = started, ...)
  pc_save_rds(list(gtfs = gtfs, extra_gtfs = if (is.null(prev)) extra_gtfs else prev$extra_gtfs, departure = departure,
               time = time, total_jobs = total_jobs, saved = Sys.time()), prev_f)
  res$inputs <- list(area = area, pbf = pbf, gtfs = gtfs, departure = departure, total_jobs = total_jobs,
                     congestion = res$congestion)
  res
}

# TRUE if all feeds exist and every one has service in its period on the day of `departure`
pc_feeds_run_on <- function(gtfs, departure) {
  if (!length(gtfs) || !all(file.exists(gtfs))) return(FALSE)
  d <- as.numeric(as.Date(departure))
  all(vapply(gtfs, function(p) {
    r <- tryCatch(pc_gtfs_range(p), error = function(e) c(NA, NA))
    !anyNA(r) && d >= r[1] && d <= r[2]
  }, logical(1)))
}
