#' Run the whole workflow for one city
#'
#' Chains [pc_ghsl_download()], [pc_osm_layers()], [pc_grid()],
#' [pc_population()], [pc_workplaces()], [pc_cells()], [pc_network()],
#' [pc_route()], [pc_congestion()], [pc_ratio()], [pc_origins()],
#' [pc_stops()], [pc_typology()] and (optionally) [pc_drivers()] and [pc_gwr()]. Each step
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
#' @param congestion Car time factors for [pc_congestion()] (`NULL`: free-flow
#'   car times), `"tomtom"` to measure them for this city with
#'   [pc_congestion_tomtom()], or `"auto"`: TomTom when a key is set
#'   ([pc_tomtom_key()]), else [pc_congestion_poznan()].
#' @param cell Grid cell size (m). Default `200`.
#' @param working_age_share See [pc_population()]. Default `0.55`.
#' @param cells_args,route_args,workplace_args Lists of further arguments to
#'   [pc_cells()], [pc_route()] and [pc_workplaces()].
#' @param drivers Fit [pc_drivers()]. Default `TRUE`.
#' @param gwr Fit [pc_gwr()] (needs the GWmodel package; skipped with a message
#'   when it is missing or the region has too few areas with PT). Default `TRUE`.
#' @param memory Java heap for r5r. Default `"16G"`.
#' @param cache_dir Folder for the inputs that do not depend on the run
#'   settings: GHSL tiles and clips, OSM layers and r5r networks. Point several
#'   runs (variants, cities) to the same folder to store these only once; files
#'   are named by a key of the area and input files, so cities do not collide.
#'   Default: `dir/inputs`.
#' @param units Optional sf polygons (e.g. municipalities) for
#'   [pc_unit_summary()]. For European cities found by [pc_find_city()] the
#'   Eurostat municipalities ([pc_lau()]) are used automatically.
#' @param started Start time for the total run time printed at the end (set by
#'   [pc_run_city()] to include the downloads).
#' @return A list with `area`, `departure`, `grid`, `cells`, `od` (pairs),
#'   `stops`, `origins` (typology and job accessibility), `destinations`
#'   (workplace view), `units` (municipality summary), `drivers`, `gwr`, `summary`
#'   (one-row city summary) and `timing`. The same results are written to
#'   `dir` as GeoPackages and CSV files.
#' @export
#' @examples
#' \dontrun{
#' # your own boundary, OpenStreetMap file and timetables (needs Java 21)
#' res <- pc_run(area = pc_area(core, region), dir = "my_city", pbf = "region.osm.pbf",
#'               gtfs = c("bus.zip", "rail.zip"), departure = as.POSIXct("2027-01-12 07:00"),
#'               total_jobs = 250000)
#' res
#' }
pc_run <- function(area, dir, pbf, gtfs, departure, total_jobs, osm_pbf = pbf, congestion = NULL, cell = 200,
                   working_age_share = 0.55, cells_args = list(), route_args = list(), workplace_args = list(),
                   drivers = TRUE, gwr = TRUE, memory = "16G", cache_dir = file.path(dir, "inputs"), units = NULL, started = Sys.time()) {
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  dir.create(cache_dir, showWarnings = FALSE, recursive = TRUE)
  # absolute paths: some steps (zip, Java) do not run from the R working directory
  cache_dir <- normalizePath(cache_dir, winslash = "/")
  dir <- normalizePath(dir, winslash = "/")
  if (!is.null(memory)) options(java.parameters = paste0("-Xmx", memory))
  timing <- list()
  # each saved step carries a key of everything it depends on; a step whose inputs or settings
  # changed is recomputed (and so is everything downstream, because keys are chained)
  kf <- file.path(dir, "step_keys.rds")
  keys <- if (file.exists(kf)) readRDS(kf) else list()
  # progress: each step prints a line when it starts and a tick with its run time when it ends
  label <- c(
             surfaces = "Residents and jobs per 200 m cell", cells = "Residential cells and workplace blocks",
             routing = "Routing every home\u2013work pair by car and by PT", congestion = "Car congestion measured with TomTom", stops = "Stops and departures",
             typology = "PT/car ratios, clusters and priority classes", drivers = "Regression models of the ratio",
             GWR = "Local effect of departure frequency (GWR)")
  step <- function(name, file, key, expr) {
    f <- file.path(dir, file)
    if (file.exists(f) && identical(keys[[file]], key)) {
      cli::cli_alert_success("{label[[name]]} {.emph (saved)}")
      return(readRDS(f))
    }
    s <- pc_step(label[[name]])
    v <- force(expr)
    pc_save_rds(v, f)
    keys[[file]] <<- key; pc_save_rds(keys, kf)
    timing[[name]] <<- as.numeric(difftime(Sys.time(), s$t0, units = "mins"))
    pc_step_done(s)
    v
  }
  cached <- function(name, expr) {            # inputs: files in the cache, nothing saved in dir
    t0 <- Sys.time(); v <- force(expr)
    s <- as.numeric(difftime(Sys.time(), t0, units = "mins"))
    if (s > 0.05) timing[[name]] <<- s
    v
  }
  s_in <- pc_step("Input layers (GHSL population and buildings, OpenStreetMap)")
  ghs_pop <- cached("GHS population", pc_ghsl_download(area, "pop", file.path(cache_dir, "ghs")))
  ghs_nres <- cached("GHS non-residential volume", pc_ghsl_download(area, "nres", file.path(cache_dir, "ghs")))
  osm <- cached("OSM layers", pc_osm_layers(osm_pbf, area, file.path(cache_dir, "osm")))
  network <- cached("OSM network", tryCatch(pc_osm_network(osm_pbf, area, file.path(cache_dir, "osm")),
                                            error = function(e) { message("map network skipped: ", conditionMessage(e)); NULL }))
  osm_stops <- cached("OSM stops", tryCatch(pc_osm_stops(osm_pbf, area, file.path(cache_dir, "osm")),
                                            error = function(e) { message("OSM stops skipped: ", conditionMessage(e)); NULL }))
  pc_step_done(s_in)
  # keys include the method version, so results computed by older calculations are recomputed
  k_grid <- pc_key(pc_method_version, area, cell, working_age_share, total_jobs,
                   workplace_args, osm_pbf, ghs_pop, ghs_nres)
  k_cells <- pc_key(k_grid, cells_args)
  k_od <- pc_key(k_cells, pbf, gtfs, departure, route_args)
  k_stops <- pc_key(area, gtfs, as.Date(departure))
  grid <- step("surfaces", "grid.rds", k_grid, {
    g <- pc_population(pc_grid(area, cell), ghs_pop, working_age_share)
    do.call(pc_workplaces, c(list(grid = g, osm = osm, total_jobs = total_jobs, ghs_nres = ghs_nres), workplace_args))
  })
  cells <- step("cells", "cells.rds", k_cells, do.call(pc_cells, c(list(grid = grid), cells_args)))
  od <- step("routing", "od.rds", k_od, {
    chunks <- file.path(dir, "od_chunks")
    ck <- file.path(chunks, "key.rds")
    # chunks of an interrupted run are reused only if they were routed with the same inputs
    if (dir.exists(chunks) && !(file.exists(ck) && identical(readRDS(ck), k_od))) unlink(chunks, recursive = TRUE)
    dir.create(chunks, showWarnings = FALSE); pc_save_rds(k_od, ck)
    nd <- file.path(cache_dir, paste0("network_", pc_key(pbf, gtfs)))
    if (!file.exists(file.path(nd, "network.dat")))
      cli::cli_alert_info("building the routing network from the street map and timetables (once per set of inputs)")
    cli::cli_alert_info("{format(nrow(cells$origins), big.mark = ',')} residential cells \u00d7 {format(nrow(cells$destinations), big.mark = ',')} workplace blocks")
    net <- pc_network(nd, pbf, gtfs, memory = NULL)
    do.call(pc_route, c(list(network = net, cells = cells, departure = departure, out_dir = chunks), route_args))
  })
  # car congestion: factors measured with TomTom for this city when a key is set (saved with the
  # run, so repeat runs send no requests), else the Poznan factors
  k_tt <- pc_key(k_od, "tomtom")
  if (identical(congestion, "auto")) {
    congestion <- if (!is.null(pc_tomtom_key()) || identical(keys[["congestion_tomtom.rds"]], k_tt)) "tomtom" else {
      cli::cli_alert_info("car times scaled with the Poznan peak factors; a TomTom API key gives factors measured for this city (see pc_tomtom_key())")
      pc_congestion_poznan()
    }
  }
  if (identical(congestion, "tomtom")) {
    congestion <- tryCatch(step("congestion", "congestion_tomtom.rds", k_tt, pc_congestion_tomtom(od, cells, departure)),
      error = function(e) {
        warning("car congestion not measured with TomTom (", conditionMessage(e), "); the Poznan factors are used instead", call. = FALSE)
        pc_congestion_poznan()
      })
  }
  k_orig <- pc_key(k_od, k_stops, pc_typology_version, is.null(osm_stops), if (is.data.frame(congestion)) congestion[c("lower_km", "upper_km", "k")] else congestion)
  od <- pc_ratio(pc_congestion(od, cells, congestion))   # seconds; not stored
  stops <- step("stops", "stops.rds", k_stops, pc_stops(gtfs, as.Date(departure), area))
  origins <- step("typology", "origins.rds", k_orig, {
    ref <- grid$pop[grid$pop >= 1 & !grid$in_core]
    pc_typology(pc_origins(od, cells, area), stops, pop_reference = ref, osm_stops = osm_stops)
  })
  drv <- if (drivers) step("drivers", "drivers.rds", pc_key(k_orig), tryCatch(pc_drivers(origins), error = function(e) {
    message("drivers skipped: ", conditionMessage(e)); NULL
  })) else NULL
  gw <- if (gwr && requireNamespace("GWmodel", quietly = TRUE)) {
    step("GWR", "gwr.rds", pc_key(k_orig, "gwr"), tryCatch(pc_gwr(origins), error = function(e) {
      message("GWR skipped: ", conditionMessage(e)); NULL
    }))
  } else {
    if (gwr) message("GWR skipped: install the GWmodel package for the map of where more frequent service helps most")
    NULL
  }
  # further outputs (seconds): job accessibility per origin, workplace view, municipalities, city summary
  acc <- pc_accessibility(od, cells)
  keep_attr <- attributes(origins)[c("summary", "moran", "pop_threshold", "no_car", "cell")]
  origins <- merge(origins, acc, by = "id", all.x = TRUE, sort = FALSE)
  for (a in names(keep_attr)) attr(origins, a) <- keep_attr[[a]]
  dest <- pc_destinations(od, cells, area)
  if (is.null(units) && !is.null(attr(area, "urau_code"))) units <- tryCatch(pc_lau(area, cache_dir), error = function(e) NULL)
  unit_sum <- if (!is.null(units)) pc_unit_summary(origins, units, core = area$core) else NULL
  cov <- pc_coverage(origins, stops, cells)
  if (cov$quality != "good") {
    warning(sprintf(paste0("input data look %s: %.0f%% of residents live within 1 km of a stop with service on the routing day ",
                           "(typically 85-100%% when the city's own buses and trams are in the timetables) and the car reaches %.0f%%. ",
                           "Many 'no PT' results may reflect missing timetables rather than missing service%s; %s."),
                    cov$quality, cov$pt_coverage_pct, cov$car_coverage_pct,
                    if (isTRUE(cov$no_timetable_pct > 0))
                      sprintf(" (for %.0f%% of residents the only stops within 600 m are mapped in OpenStreetMap but served by no timetable; such cells are shown as 'No timetable data')",
                              cov$no_timetable_pct) else "",
                    pc_gtfs_hint(attr(area, "country_code"))),
            call. = FALSE)
  }
  res <- list(area = area, departure = departure, grid = grid, cells = cells, od = od, stops = stops, origins = origins,
              destinations = dest, units = unit_sum, drivers = drv, gwr = gw, coverage = cov, congestion = congestion,
              network = network, timing = timing)
  res$summary <- pc_city_summary(res)
  class(res) <- c("pc_result", "list")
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
  cli::cli_alert_success("Done in {pc_elapsed(started)}")
  res
}

# elapsed time since t0, as "38 s" or "4.3 min"
pc_elapsed <- function(t0) {
  s <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  if (s < 90) sprintf("%.0f s", s) else sprintf("%.1f min", s / 60)
}

# progress of one step: a live status line with a spinner in a console, plain "start" and
# "done [time]" lines in logs and non-interactive runs (where status lines run into messages)
pc_step <- function(msg, .envir = parent.frame()) {
  id <- if (cli::is_dynamic_tty()) cli::cli_progress_step(msg, .envir = .envir) else { cli::cli_alert_info(msg); NULL }
  list(msg = msg, t0 = Sys.time(), id = id)
}
pc_step_done <- function(s, .envir = parent.frame()) {
  if (!is.null(s$id)) cli::cli_progress_done(id = s$id, .envir = .envir) else
    cli::cli_alert_success(paste0(s$msg, " {.emph [", pc_elapsed(s$t0), "]}"))
}
