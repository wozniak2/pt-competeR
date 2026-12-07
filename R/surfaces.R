#' Square grid over the region
#'
#' @param area A [pc_area()] object.
#' @param cell Cell size in metres (200 in the reference study). Default `200`.
#' @return sf polygons with `cell_id`, `in_core` (centroid in the core city)
#'   and `x`, `y` (centroid coordinates in the area CRS).
#' @export
#' @examples
#' g <- pc_grid(livorno$area)
#' table(g$in_core)
pc_grid <- function(area, cell = 200) {
  g <- sf::st_make_grid(area$region, cellsize = cell, what = "polygons", square = TRUE)
  g <- g[lengths(sf::st_intersects(g, area$region)) > 0]
  cen <- sf::st_centroid(g)
  xy <- sf::st_coordinates(cen)
  out <- sf::st_sf(cell_id = seq_along(g), in_core = lengths(sf::st_intersects(cen, area$core)) > 0,
                   x = xy[, 1], y = xy[, 2], geometry = g)
  attr(out, "cell") <- cell
  out
}

# sum of a raster within each grid cell (area-weighted, exact)
pc_zonal_sum <- function(r, grid) {
  if (is.character(r)) r <- terra::rast(r)
  gp <- sf::st_transform(sf::st_geometry(grid), terra::crs(r))
  v <- exactextractr::exact_extract(r, sf::st_sf(geometry = gp), "sum", progress = FALSE)
  v[is.na(v)] <- 0
  v
}

#' Residents per grid cell from GHS-POP
#'
#' @param grid Output of [pc_grid()].
#' @param ghs_pop Path or SpatRaster of GHS-POP (see [pc_ghsl_download()]).
#' @param working_age_share Multiplier from total to commuting-age population.
#'   The default 0.55 is the ratio of working-age (26-60) register population
#'   to GHS-POP in the Poznan reference study; it keeps the residents cutoff
#'   comparable. Set to 1 to keep total population.
#' @return `grid` with a column `pop`.
#' @export
#' @examples
#' \dontrun{
#' g <- pc_grid(livorno$area)
#' g <- pc_population(g, pc_ghsl_download(livorno$area, "pop", dir = tempdir()))
#' sum(g$pop)
#' }
pc_population <- function(grid, ghs_pop, working_age_share = 0.55) {
  grid$pop <- pc_zonal_sum(ghs_pop, grid) * working_age_share
  grid
}

#' Workplaces per grid cell from OpenStreetMap (GHSL fallback)
#'
#' Jobs are distributed like the reference study (Eq. 1): a building term that
#' locates large employers and a point term that adds dispersed small firms,
#' `jobs = total_jobs * ((1 - poi_share) * b / sum(b) + poi_share * p / sum(p))`.
#' The building term `b` is the floor area of non-residential OSM buildings
#' (footprint x `building:levels`, 1 where missing). Where OSM building types
#' are sparse (share of typed footprint area below `min_typed_share`) and a
#' GHSL non-residential volume raster is given, `b` is taken from GHSL
#' instead. The point term `p` counts job-generating OSM points of interest
#' (shops, offices, crafts, health care, schools, services).
#'
#' In the Poznan test the OSM variant reproduced the register-based origin
#' PT/car ratio at r = 0.997 and matched district employment shares more
#' closely than the register-based surface.
#'
#' @param grid Output of [pc_grid()].
#' @param osm Output of [pc_osm_layers()].
#' @param total_jobs Total number of jobs in the scope (for example registered
#'   employment of the core city).
#' @param ghs_nres Optional path or SpatRaster of GHS-BUILT-V non-residential
#'   volume (see [pc_ghsl_download()]).
#' @param scope `"core"` puts all jobs in the core city (destinations are core
#'   cells, as in the reference study); `"region"` spreads them over the region. Default `"core"`.
#' @param poi_share Weight of the point term (0.2 in the reference study). Default `0.2`.
#' @param building_source `"auto"`, `"osm"` or `"ghs"`. Default `"auto"`.
#' @param min_typed_share Threshold for `"auto"`. Default `0.25`.
#' @return `grid` with columns `jobs`, `bld` (building term) and `poi`, and
#'   attributes `building_source` and `typed_share`.
#' @export
#' @examples
#' \dontrun{
#' g <- pc_grid(livorno$area)
#' pbf <- pc_osm_download(livorno$area)
#' osm <- pc_osm_layers(pbf, livorno$area, tempdir())
#' g <- pc_workplaces(g, osm, total_jobs = 44902)
#' }
pc_workplaces <- function(grid, osm, total_jobs, ghs_nres = NULL, scope = c("core", "region"),
                          poi_share = 0.2, building_source = c("auto", "osm", "ghs"), min_typed_share = 0.25) {
  scope <- match.arg(scope); building_source <- match.arg(building_source)
  crs <- sf::st_crs(grid)
  in_scope <- if (scope == "core") grid$in_core else rep(TRUE, nrow(grid))
  hull <- sf::st_as_text(sf::st_transform(sf::st_as_sfc(sf::st_bbox(grid[in_scope, ])), 4326))
  cell_of <- function(pts) {
    j <- sf::st_intersects(sf::st_transform(pts, crs), grid[in_scope, ])
    idx <- which(in_scope)[vapply(j, function(v) if (length(v)) v[1] else NA_integer_, integer(1))]
    idx
  }
  # points of interest: points + polygon centroids
  pt <- sf::st_read(osm$points, wkt_filter = hull, quiet = TRUE)
  pt <- pt[pc_is_poi(pt), ]
  mp <- sf::st_read(osm$multipolygons, wkt_filter = hull, quiet = TRUE)
  mp_poi <- mp[pc_is_poi(mp), ]
  poi_geom <- c(sf::st_geometry(pt), suppressWarnings(sf::st_point_on_surface(sf::st_make_valid(sf::st_geometry(mp_poi)))))
  p <- tabulate(cell_of(poi_geom), nbins = nrow(grid))
  # buildings
  bl <- mp[!is.na(mp$building), ]
  bl <- bl[!sf::st_is_empty(bl), ]
  blg <- sf::st_transform(sf::st_make_valid(sf::st_geometry(bl)), crs)
  ar <- as.numeric(sf::st_area(blg))
  typed_share <- sum(ar[bl$building != "yes"]) / sum(ar)
  keep <- bl$building %in% pc_nonres_buildings | (bl$building == "yes" & pc_is_poi(bl))
  lev <- suppressWarnings(as.numeric(pc_tag(bl$other_tags[keep], "building:levels")))
  lev[is.na(lev) | lev <= 0] <- 1
  fa <- ar[keep] * pmin(lev, 60)
  idx <- cell_of(suppressWarnings(sf::st_point_on_surface(blg[keep])))
  b_osm <- vapply(split(fa, factor(idx, levels = seq_len(nrow(grid)))), sum, numeric(1))
  src <- building_source
  if (src == "auto") src <- if (typed_share < min_typed_share && !is.null(ghs_nres)) "ghs" else "osm"
  if (src == "ghs") {
    if (is.null(ghs_nres)) stop("building_source = 'ghs' needs ghs_nres")
    b <- pc_zonal_sum(ghs_nres, grid)
  } else b <- unname(b_osm)
  b[!in_scope] <- 0; p[!in_scope] <- 0
  if (sum(b) == 0 && src == "osm" && !is.null(ghs_nres)) {    # no non-residential OSM building at all
    src <- "ghs"; b <- pc_zonal_sum(ghs_nres, grid); b[!in_scope] <- 0
  }
  if (sum(b) == 0 && sum(p) == 0) stop("no workplace information (OSM buildings, POIs or GHSL) in the core")
  if (sum(b) == 0) poi_share <- 1
  sb <- max(sum(b), 1); sp <- sum(p)
  if (sp == 0) { poi_share <- 0; sp <- 1 }
  grid$bld <- b; grid$poi <- p
  grid$jobs <- total_jobs * ((1 - poi_share) * b / sb + poi_share * p / sp)
  attr(grid, "building_source") <- src
  attr(grid, "typed_share") <- typed_share
  message(sprintf("workplaces: building term from %s (OSM typed footprint share %.0f%%), %d POIs, %.0f jobs",
                  toupper(src), 100 * typed_share, sum(p), sum(grid$jobs)))
  grid
}

#' Origin and destination cells
#'
#' r5r runs one search per origin and reaches all destinations in it, so the
#' routing time grows with the number of origins; the number of destinations
#' mainly drives the size of the output. Origin cells need at least 10
#' residents, as in the reference study (in the Poznan test this keeps 86% of
#' residents; `min_pop = 30` keeps 58% and routes about a third faster), and
#' destinations are merged into 400 m job-weighted blocks with at least 50 jobs.
#'
#' @param grid Grid with `pop` and `jobs` (see [pc_population()],
#'   [pc_workplaces()]).
#' @param min_pop,min_jobs Cutoffs per origin cell and per destination (cell or
#'   block). Reference study: 10 and 30 on 200 m cells. Defaults: `min_pop = 10`, `min_jobs = 50`.
#' @param scope `"ring_to_core"`: origins outside the core, destinations in the
#'   core (reference study); `"all_to_core"`: origins anywhere. Default `"ring_to_core"`.
#' @param dest_aggregate Integer factor merging destination cells into coarser
#'   blocks (2 = 400 m) before routing; jobs are summed and the block is placed
#'   at its job-weighted centroid. 1 keeps grid cells. Default `2`.
#' @param origin_aggregate Same for origins (residents summed, population-
#'   weighted centroid). This is the main lever on routing time (about
#'   factor^2), at the cost of a coarser typology. Default `1`.
#' @param max_origins Upper limit on origins: if a large region (e.g. a
#'   satellite town whose commuting area is a whole capital region) has more,
#'   origins are merged into coarser blocks until it fits, with a message. Default `15000`.
#' @return A list of sf points in WGS84 (`origins`, `destinations`, with `id`,
#'   `pop`/`jobs`, and projected `x`, `y`) and a `kept` table with the share of
#'   residents and jobs retained.
#' @export
#' @examples
#' # a synthetic surface: residents outside the core, jobs inside it
#' g <- pc_grid(livorno$area)
#' set.seed(1)
#' g$pop <- ifelse(g$in_core, 0, stats::rpois(nrow(g), 20))
#' g$jobs <- ifelse(g$in_core, stats::rpois(nrow(g), 60), 0)
#' cl <- pc_cells(g)
#' cl$kept
pc_cells <- function(grid, min_pop = 10, min_jobs = 50, scope = c("ring_to_core", "all_to_core"),
                     dest_aggregate = 2L, origin_aggregate = 1L, max_origins = 15000) {
  scope <- match.arg(scope)
  crs <- sf::st_crs(grid)
  cell <- attr(grid, "cell"); if (is.null(cell)) cell <- 200
  agg <- function(d, w, f) {
    if (f <= 1) return(d)
    s <- cell * f
    d[, blk := paste(floor(x / s), floor(y / s))]
    d <- d[get(w) > 0, c(list(id = id[which.max(get(w))], x = sum(x * get(w)) / sum(get(w)),
                               y = sum(y * get(w)) / sum(get(w))), stats::setNames(list(sum(get(w))), w)), by = "blk"]
    d[, blk := NULL]
    d
  }
  o_in <- scope == "all_to_core" | !grid$in_core
  O0 <- data.table::data.table(id = grid$cell_id, pop = grid$pop, x = grid$x, y = grid$y)[o_in]
  repeat {
    O <- agg(data.table::copy(O0), "pop", origin_aggregate)
    O <- O[pop >= min_pop]
    if (nrow(O) <= max_origins || origin_aggregate >= 5) break
    origin_aggregate <- origin_aggregate + 1L
    message(sprintf("more than %s origins: merging origin cells into %d m blocks", format(max_origins, big.mark = ","),
                    cell * origin_aggregate))
  }
  D <- agg(data.table::data.table(id = grid$cell_id, jobs = grid$jobs, x = grid$x, y = grid$y)[grid$in_core], "jobs", dest_aggregate)
  D <- D[jobs >= min_jobs]
  to_sf <- function(d) {
    p <- sf::st_as_sf(as.data.frame(d), coords = c("x", "y"), crs = crs, remove = FALSE)
    sf::st_transform(p, 4326)
  }
  ring_pop <- sum(grid$pop[o_in])
  kept <- data.frame(origins = nrow(O), destinations = nrow(D),
                     pop_kept_pct = 100 * sum(O$pop) / ring_pop,
                     jobs_kept_pct = 100 * sum(D$jobs) / sum(grid$jobs[grid$in_core]),
                     pairs = as.numeric(nrow(O)) * nrow(D), scope = scope)
  message(sprintf("%d origins (%.1f%% of residents), %d destinations (%.1f%% of jobs), %.2f M pairs",
                  kept$origins, kept$pop_kept_pct, kept$destinations, kept$jobs_kept_pct, kept$pairs / 1e6))
  O <- to_sf(O); attr(O, "cell") <- cell * max(1L, origin_aggregate)
  list(origins = O, destinations = to_sf(D), kept = kept)
}
utils::globalVariables("blk")
