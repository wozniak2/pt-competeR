#' Map of the investment priority typology
#'
#' The view is zoomed to the region's main land area and the origins, so
#' small offshore islands that belong to a municipality do not shrink the map.
#'
#' @param origins Output of [pc_typology()].
#' @param area A [pc_area()] object.
#' @param title Optional title.
#' @param cell Grid cell size used for the origins (m).
#' @return A ggplot object.
#' @export
pc_map <- function(origins, area, title = NULL, cell = 200) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) stop("pc_map() needs ggplot2")
  lv <- c("High priority - no nearby stop", "High priority - infrequent service", "Medium priority",
          "Unexplained car dominance")
  o <- origins[!is.na(origins$priority) & origins$priority %in% lv, ]
  o <- sf::st_sf(priority = factor(o$priority, levels = lv),
                 geometry = sf::st_buffer(sf::st_geometry(o), cell / 2, endCapStyle = "SQUARE"))
  cols <- stats::setNames(c("#d7191c", "#fdae61", "#1a9641", "#e6c619"), lv)
  parts <- sf::st_cast(sf::st_union(area$region), "POLYGON")
  main <- parts[which.max(as.numeric(sf::st_area(parts)))]
  bb <- sf::st_bbox(c(main, sf::st_geometry(sf::st_buffer(origins, 500))))
  ggplot2::ggplot() +
    ggplot2::geom_sf(data = sf::st_sf(geometry = area$region), fill = "grey96", colour = "grey60", linewidth = 0.3) +
    ggplot2::geom_sf(data = sf::st_sf(geometry = area$core), fill = "grey85", colour = "grey30", linewidth = 0.3) +
    ggplot2::geom_sf(data = o, ggplot2::aes(fill = priority), colour = NA) +
    ggplot2::scale_fill_manual(values = cols, name = NULL, drop = FALSE) +
    ggplot2::coord_sf(xlim = bb[c(1, 3)], ylim = bb[c(2, 4)], expand = TRUE, datum = NA) +
    ggplot2::ggtitle(title) +
    ggplot2::theme_void(base_size = 12) +
    ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", hjust = 0.5), legend.position = "bottom",
                   legend.direction = "vertical")
}
utils::globalVariables("priority")

#' Run the whole workflow for one city
#'
#' Chains [pc_ghs_download()], [pc_osm_layers()], [pc_grid()],
#' [pc_population()], [pc_workplaces()], [pc_cells()], [pc_network()],
#' [pc_route()], [pc_congestion()], [pc_ratio()], [pc_origins()],
#' [pc_stops()], [pc_typology()] and (optionally) [pc_drivers()]. Each step
#' saves its result in `dir` and is skipped when the file exists, so a run can
#' be resumed and single steps redone by deleting their file.
#'
#' @param area A [pc_area()] object.
#' @param dir Output folder.
#' @param pbf OSM `.pbf` for routing (ideally clipped to the region).
#' @param gtfs GTFS `.zip` files.
#' @param departure POSIXct departure time.
#' @param total_jobs Jobs to distribute (see [pc_workplaces()]).
#' @param osm_pbf OSM `.pbf` for workplaces (default `pbf`; it needs buildings
#'   and points of interest, so not a roads-only file).
#' @param congestion Car time factors for [pc_congestion()].
#' @param cell Grid cell size (m).
#' @param working_age_share See [pc_population()].
#' @param cells_args,route_args,workplace_args Lists of further arguments to
#'   [pc_cells()], [pc_route()] and [pc_workplaces()].
#' @param drivers Fit [pc_drivers()].
#' @param memory Java heap for r5r.
#' @param cache_dir Folder for the inputs that do not depend on the run
#'   settings: GHSL tiles and clips, OSM layers and r5r networks. Point several
#'   runs (variants, cities) to the same folder to store these only once; files
#'   are named by a key of the area and input files, so cities do not collide.
#'   Default: `dir/inputs`.
#' @param units Optional sf polygons (e.g. municipalities) for
#'   [pc_unit_summary()]. For European cities found by [pc_find_city()] the
#'   Eurostat municipalities ([pc_lau()]) are used automatically.
#' @return A list with `area`, `departure`, `grid`, `cells`, `od` (pairs),
#'   `stops`, `origins` (typology and job accessibility), `destinations`
#'   (workplace view), `units` (municipality summary), `drivers`, `summary`
#'   (one-row city summary) and `timing`. The same results are written to
#'   `dir` as GeoPackages and CSV files.
#' @export
pc_run <- function(area, dir, pbf, gtfs, departure, total_jobs, osm_pbf = pbf, congestion = NULL, cell = 200,
                   working_age_share = 0.55, cells_args = list(), route_args = list(), workplace_args = list(),
                   drivers = TRUE, memory = "16G", cache_dir = file.path(dir, "inputs"), units = NULL) {
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  dir.create(cache_dir, showWarnings = FALSE, recursive = TRUE)
  if (!is.null(memory)) options(java.parameters = paste0("-Xmx", memory))
  timing <- list()
  step <- function(name, file, expr) {
    f <- file.path(dir, file)
    if (file.exists(f)) return(readRDS(f))
    t0 <- Sys.time(); message("== ", name)
    v <- force(expr)
    saveRDS(v, f)
    timing[[name]] <<- as.numeric(difftime(Sys.time(), t0, units = "mins"))
    v
  }
  cached <- function(name, expr) {            # inputs: files in the cache, nothing saved in dir
    t0 <- Sys.time(); v <- force(expr)
    s <- as.numeric(difftime(Sys.time(), t0, units = "mins"))
    if (s > 0.05) { message("== ", name); timing[[name]] <<- s }
    v
  }
  ghs_pop <- cached("GHS population", pc_ghs_download(area, "pop", file.path(cache_dir, "ghs")))
  ghs_nres <- cached("GHS non-residential volume", pc_ghs_download(area, "nres", file.path(cache_dir, "ghs")))
  osm <- cached("OSM layers", pc_osm_layers(osm_pbf, area, file.path(cache_dir, "osm")))
  grid <- step("surfaces", "grid.rds", {
    g <- pc_population(pc_grid(area, cell), ghs_pop, working_age_share)
    do.call(pc_workplaces, c(list(grid = g, osm = osm, total_jobs = total_jobs, ghs_nres = ghs_nres), workplace_args))
  })
  cells <- step("cells", "cells.rds", do.call(pc_cells, c(list(grid = grid), cells_args)))
  od <- step("routing", "od.rds", {
    net <- pc_network(file.path(cache_dir, paste0("network_", pc_key(pbf, gtfs))), pbf, gtfs, memory = NULL)
    do.call(pc_route, c(list(network = net, cells = cells, departure = departure,
                             out_dir = file.path(dir, "od_chunks")), route_args))
  })
  od <- pc_ratio(pc_congestion(od, cells, congestion))   # seconds; not stored
  stops <- step("stops", "stops.rds", pc_stops(gtfs, as.Date(departure), area))
  origins <- step("typology", "origins.rds", {
    ref <- grid$pop[grid$pop >= 1 & !grid$in_core]
    pc_typology(pc_origins(od, cells, area), stops, pop_reference = ref)
  })
  drv <- if (drivers) step("drivers", "drivers.rds", pc_drivers(origins)) else NULL
  # further outputs (seconds): job accessibility per origin, workplace view, municipalities, city summary
  acc <- pc_accessibility(od, cells)
  keep_attr <- attributes(origins)[c("summary", "moran", "pop_threshold")]
  origins <- merge(origins, acc, by = "id", all.x = TRUE, sort = FALSE)
  for (a in names(keep_attr)) attr(origins, a) <- keep_attr[[a]]
  dest <- pc_destinations(od, cells, area)
  if (is.null(units) && !is.null(attr(area, "urau_code"))) units <- tryCatch(pc_lau(area, cache_dir), error = function(e) NULL)
  unit_sum <- if (!is.null(units)) pc_unit_summary(origins, units) else NULL
  res <- list(area = area, departure = departure, grid = grid, cells = cells, od = od, stops = stops, origins = origins,
              destinations = dest, units = unit_sum, drivers = drv, timing = timing)
  res$summary <- pc_city_summary(res)
  sf::st_write(origins, file.path(dir, "origins.gpkg"), delete_dsn = TRUE, quiet = TRUE)
  sf::st_write(dest, file.path(dir, "destinations.gpkg"), delete_dsn = TRUE, quiet = TRUE)
  if (!is.null(unit_sum)) {
    sf::st_write(unit_sum, file.path(dir, "municipalities.gpkg"), delete_dsn = TRUE, quiet = TRUE)
    utils::write.csv(sf::st_drop_geometry(unit_sum), file.path(dir, "municipality_summary.csv"), row.names = FALSE)
  }
  utils::write.csv(attr(origins, "summary"), file.path(dir, "typology_summary.csv"), row.names = FALSE)
  utils::write.csv(pc_pair_summary(od), file.path(dir, "pair_summary.csv"), row.names = FALSE)
  utils::write.csv(res$summary, file.path(dir, "city_summary.csv"), row.names = FALSE)
  if (length(timing)) {
    tf <- file.path(dir, "timing.csv")
    old <- if (file.exists(tf)) utils::read.csv(tf) else NULL
    utils::write.csv(rbind(old, data.frame(step = names(timing), minutes = round(unlist(timing), 2))), tf, row.names = FALSE)
  }
  res
}
