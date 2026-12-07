#' Jobs reachable by PT and by car
#'
#' Cumulative job accessibility of each origin: the jobs at destinations
#' reachable within each travel-time threshold by PT and by (peak) car, and
#' their ratio. Accessibility says how many jobs PT reaches; the PT/car ratio
#' says how it compares with the car on the same trips; the two together show
#' where good access still leaves PT uncompetitive.
#'
#' @param od Output of [pc_ratio()].
#' @param cells Output of [pc_cells()].
#' @param thresholds Travel-time thresholds in minutes. Default `c(30, 45, 60)`.
#' @return A data.table with one row per origin (`id`) and, for each threshold
#'   `t`, `jobs_pt_t`, `jobs_car_t` and `acc_ratio_t` (PT jobs / car jobs).
#' @export
#' @examples
#' a <- pc_accessibility(livorno$od, livorno$cells)
#' head(a)
pc_accessibility <- function(od, cells, thresholds = c(30, 45, 60)) {
  J <- data.table::data.table(to_id = as.integer(cells$destinations$id), jobs = cells$destinations$jobs)
  x <- merge(od[, c("from_id", "to_id", "pt_time", "car_time_cal")], J, by = "to_id")
  out <- data.table::data.table(id = as.integer(cells$origins$id))
  for (t in thresholds) {
    a <- x[, list(pt = sum(jobs[!is.na(pt_time) & pt_time <= t]), car = sum(jobs[car_time_cal <= t])), by = "from_id"]
    data.table::setnames(a, c("from_id", "pt", "car"), c("id", paste0("jobs_pt_", t), paste0("jobs_car_", t)))
    out <- merge(out, a, by = "id", all.x = TRUE)
  }
  for (t in thresholds) {
    pt <- paste0("jobs_pt_", t); car <- paste0("jobs_car_", t)
    out[is.na(get(pt)), (pt) := 0]; out[is.na(get(car)), (car) := 0]
    out[, (paste0("acc_ratio_", t)) := ifelse(get(car) > 0, get(pt) / get(car), NA_real_)]
  }
  out
}

#' Competitiveness seen from the workplaces
#'
#' For each destination (workplace cell or block): how many residents of the
#' region can reach it by car, how many by PT, for how many PT is comparable
#' with the car (ratio up to `comparable`), and the resident-weighted mean
#' ratio. Workplaces that PT serves poorly from most of the region stand out.
#'
#' @param od Output of [pc_ratio()].
#' @param cells Output of [pc_cells()].
#' @param area A [pc_area()] object.
#' @param comparable Ratio counted as comparable. Default `1.5`.
#' @return sf points (area CRS) with `id`, `jobs`, `residents_car`,
#'   `residents_pt`, `pct_residents_pt`, `pct_residents_comparable`,
#'   `mean_ratio`.
#' @export
#' @examples
#' d <- pc_destinations(livorno$od, livorno$cells, livorno$area)
#' head(sf::st_drop_geometry(d))
pc_destinations <- function(od, cells, area, comparable = 1.5) {
  P <- data.table::data.table(from_id = as.integer(cells$origins$id), pop = cells$origins$pop)
  x <- merge(od[, c("from_id", "to_id", "ratio")], P, by = "from_id")
  d <- x[, list(residents_car = sum(pop), residents_pt = sum(pop[!is.na(ratio)]),
                residents_comparable = sum(pop[!is.na(ratio) & ratio <= comparable]),
                mean_ratio = sum((ratio * pop)[!is.na(ratio)]) / sum(pop[!is.na(ratio)])), by = "to_id"]
  d[, `:=`(pct_residents_pt = 100 * residents_pt / residents_car,
           pct_residents_comparable = 100 * residents_comparable / residents_car)]
  D <- data.table::data.table(to_id = as.integer(cells$destinations$id), jobs = cells$destinations$jobs,
                              x = cells$destinations$x, y = cells$destinations$y)
  d <- merge(D, d, by = "to_id", all.x = TRUE)
  data.table::setnames(d, "to_id", "id")
  sf::st_as_sf(as.data.frame(d), coords = c("x", "y"), crs = area$crs, remove = FALSE)
}
utils::globalVariables(c("residents_pt", "residents_car", "residents_comparable"))

#' Municipal boundaries of the region (Eurostat LAU 2021)
#'
#' Local administrative units (municipalities) whose interior point lies in
#' the region, from the Eurostat GISCO LAU 2021 file (downloaded once, 65 MB,
#' all of Europe), with their 2021 population.
#'
#' @param area A [pc_area()] object.
#' @param cache_dir Cache folder (default [pc_cache_dir()]).
#' @return sf polygons (area CRS) with `LAU_ID`, `LAU_NAME`, `POP_2021`,
#'   `AREA_KM2`.
#' @export
#' @examples
#' \dontrun{
#' # downloads the Eurostat municipal boundaries once (about 90 MB)
#' units <- pc_lau(livorno$area)
#' }
pc_lau <- function(area, cache_dir = pc_cache_dir()) {
  u <- sf::st_make_valid(sf::st_transform(pc_lau_read(cache_dir, area$region), area$crs))
  inside <- lengths(sf::st_intersects(suppressWarnings(sf::st_point_on_surface(u)), area$region)) > 0
  u[inside, c("LAU_ID", "LAU_NAME", "POP_2021", "AREA_KM2")]
}

#' Summary per municipality (or any set of areas)
#'
#' Aggregates the origins of [pc_typology()] to areal units: residents
#' covered, the resident-weighted mean PT/car ratio, the share of residents
#' without any PT itinerary, and the share of residents in each priority class.
#'
#' @param origins Output of [pc_typology()].
#' @param units sf polygons, e.g. from [pc_lau()].
#' @param name_col Column with the unit name. Default `"LAU_NAME"`.
#' @param core Optional core city polygon (`area$core`). Units lying mostly (at
#'   least half their area) in the core are left out: the residents of the
#'   core are not origins (they live where the jobs are), so such a unit would
#'   show only the few cells on its edge. [pc_run()] passes the core.
#' @return `units` with `origins`, `residents`, `mean_ratio`, `pct_no_pt`,
#'   `pct_high_priority` and one `pct_` column per priority class; `NULL` when
#'   no unit outside the core has origin cells (a region that is the city alone).
#' @export
#' @examples
#' o <- pc_typology(pc_origins(livorno$od, livorno$cells, livorno$area), livorno$stops)
#' u <- pc_unit_summary(o, livorno$units, core = livorno$area$core)
#' sf::st_drop_geometry(u)[, c("LAU_NAME", "residents", "pct_high_priority")]
pc_unit_summary <- function(origins, units, name_col = "LAU_NAME", core = NULL) {
  units <- sf::st_transform(units, sf::st_crs(origins))
  if (!is.null(core)) {
    core <- sf::st_union(sf::st_transform(sf::st_geometry(core), sf::st_crs(origins)))
    a <- as.numeric(sf::st_area(units))
    in_core <- vapply(seq_len(nrow(units)), function(i) {
      g <- suppressWarnings(sf::st_intersection(sf::st_geometry(units)[i], core))
      if (length(g)) sum(as.numeric(sf::st_area(g))) / a[i] else 0
    }, numeric(1)) >= 0.5
    if (any(in_core)) {
      nm <- if (name_col %in% names(units)) units[[name_col]][in_core] else which(in_core)
      message("left out of the municipal summary as part of the core city: ", paste(nm, collapse = ", "))
      units <- units[!in_core, ]
    }
  }
  j <- sf::st_intersects(origins, units)
  o <- sf::st_drop_geometry(origins)
  o$unit <- vapply(j, function(v) if (length(v)) v[1] else NA_integer_, integer(1))
  o <- o[!is.na(o$unit), ]
  if (!nrow(o)) {
    message("no municipality outside the core city has origin cells: no municipal summary")
    return(NULL)
  }
  cls <- levels(origins$priority)
  agg <- do.call(rbind, lapply(split(o, o$unit), function(z) {
    w <- z$pop; r <- !z$no_pt & !pc_gap(z)
    pr <- as.character(z$priority)
    d <- data.frame(unit = z$unit[1], origins = nrow(z), residents = round(sum(w)),
                    mean_ratio = if (any(r)) sum(z$ratio[r] * w[r]) / sum(w[r]) else NA_real_,
                    pct_no_pt = 100 * sum(w[z$no_pt]) / sum(w),
                    pct_high_priority = 100 * sum(w[pr %in% cls[1:2]], na.rm = TRUE) / sum(w))
    for (k in setdiff(cls, "Low priority")) d[[paste0("pct_", gsub("[^a-z]+", "_", tolower(k)))]] <- 100 * sum(w[pr %in% k], na.rm = TRUE) / sum(w)
    d
  }))
  units <- units[, setdiff(names(units), setdiff(names(agg), "unit"))]   # a summary run again replaces the old one
  units$unit <- seq_len(nrow(units))
  out <- merge(units, agg, by = "unit", all.x = TRUE)
  out$unit <- NULL
  out[order(-out$pct_high_priority), ]
}

#' How complete are the input data?
#'
#' Results are only as good as the timetables and street network behind them.
#' Three checks, over the residents of all origin cells:
#' * `pt_coverage_pct`: residents within 1 km of a stop with service on the
#'   routing day. Where the city's own buses and trams are in the GTFS data
#'   this is typically 85-100%; far lower values mean local feeds are missing
#'   (only rail, or a regional feed) and most "no PT" results reflect the data,
#'   not the service.
#' * `car_coverage_pct`: residents the car reaches within the car limit.
#' * `pt_reached_pct`: residents with at least one PT itinerary to the city.
#' * `no_timetable_pct`: residents whose only stop within 600 m is mapped in
#'   OpenStreetMap but served by no timetable (NA without [pc_osm_stops()];
#'   see [pc_typology()]).
#'
#' `quality` is `"good"` (PT coverage >= 80% and car coverage >= 95%),
#' `"partial"` (>= 60% and >= 80%) or `"incomplete"`. A city that would be
#' `"good"` is `"partial"` when 10% or more of its residents have no timetable
#' data (`no_timetable_pct`).
#'
#' @param origins Output of [pc_typology()] (or [pc_origins()]).
#' @param stops Output of [pc_stops()].
#' @param cells Output of [pc_cells()].
#' @return A one-row data.frame.
#' @export
#' @examples
#' o <- pc_typology(pc_origins(livorno$od, livorno$cells, livorno$area), livorno$stops)
#' pc_coverage(o, livorno$stops, livorno$cells)
pc_coverage <- function(origins, stops, cells) {
  O <- sf::st_transform(cells$origins, sf::st_crs(stops))
  served <- stops[stops$n_departures > 0, ]
  near <- if (nrow(served)) {
    nn <- sf::st_nearest_feature(O, served)
    as.numeric(sf::st_distance(O, served[nn, ], by_element = TRUE)) <= 1000
  } else rep(FALSE, nrow(O))
  w <- O$pop; tot <- sum(w)
  car_ok <- !as.integer(O$id) %in% attr(origins, "no_car")$from_id
  pt_ok <- as.integer(O$id) %in% origins$id[!origins$no_pt]
  pt_cov <- 100 * sum(w[near]) / tot; car_cov <- 100 * sum(w[car_ok]) / tot
  # residents whose only stop within 600 m is one mapped in OSM that no timetable serves
  gap <- if (!is.null(origins$dist_to_untimetabled_stop_m)) {
    o <- sf::st_drop_geometry(origins)[, c("id", "dist_to_stop_m", "dist_to_untimetabled_stop_m")]
    i <- match(as.integer(O$id), o$id)
    !is.na(i) & o$dist_to_untimetabled_stop_m[i] < 600 & o$dist_to_stop_m[i] >= 600
  } else NULL
  gap_pct <- if (is.null(gap)) NA_real_ else 100 * sum(w[gap]) / tot
  q <- if (pt_cov >= 80 && car_cov >= 95) "good" else if (pt_cov >= 60 && car_cov >= 80) "partial" else "incomplete"
  # a timetable missing for many residents is not good data, even where the other stops are served
  if (q == "good" && isTRUE(gap_pct >= 10)) q <- "partial"
  data.frame(pt_coverage_pct = round(pt_cov, 1), car_coverage_pct = round(car_cov, 1),
             pt_reached_pct = round(100 * sum(w[pt_ok]) / tot, 1),
             no_timetable_pct = round(gap_pct, 1),
             served_stops = nrow(served), quality = q)
}

#' One-row summary of a city run
#'
#' Headline indicators for comparing cities: size, coverage, median times and
#' ratio, shares of pairs by class, resident-weighted origin ratio, share of
#' residents without PT and in the high-priority classes, spatial
#' clustering, and job accessibility by PT relative to car.
#'
#' @param res Output of [pc_run()] or [pc_run_city()].
#' @param name City name.
#' @return A one-row data.frame. Bind several with `rbind()` (or use
#'   [pc_compare_cities()]).
#' @export
#' @examples
#' o <- pc_typology(pc_origins(livorno$od, livorno$cells, livorno$area), livorno$stops)
#' run <- list(area = livorno$area, departure = livorno$departure, od = livorno$od,
#'             origins = o, cells = livorno$cells)
#' t(pc_city_summary(run))
pc_city_summary <- function(res, name = attr(res$area, "name", exact = TRUE)) {
  if (is.null(name)) name <- NA_character_
  od <- res$od; o <- res$origins; k <- res$cells$kept
  ps <- pc_pair_summary(od)
  w <- o$pop; r <- !o$no_pt & !pc_gap(o)
  pr <- as.character(o$priority)
  hp <- levels(o$priority)[1:2]
  acc <- if (!is.null(o$acc_ratio_60)) stats::weighted.mean(o$acc_ratio_60, w, na.rm = TRUE) else NA_real_
  cov <- if (!is.null(res$coverage)) res$coverage else
    data.frame(pt_coverage_pct = NA_real_, car_coverage_pct = NA_real_, pt_reached_pct = NA_real_, no_timetable_pct = NA_real_,
               served_stops = NA_integer_,
               quality = NA_character_)
  out <- data.frame(
    city = name,
    data_quality = cov$quality,
    date = if (!is.null(res$departure)) format(as.Date(res$departure)) else NA_character_,
    region_km2 = round(as.numeric(sf::st_area(res$area$region)) / 1e6),
    core_km2 = round(as.numeric(sf::st_area(res$area$core)) / 1e6),
    origins = k$origins, destinations = k$destinations, pairs = k$pairs,
    pct_residents_kept = round(k$pop_kept_pct, 1),
    median_pt_min = round(attr(ps, "median_pt_min"), 1), median_car_min = round(attr(ps, "median_car_min"), 1),
    median_ratio = round(stats::median(od$ratio, na.rm = TRUE), 2),
    pct_pairs_comparable = round(sum(ps$pct_of_pt_pairs[1:2]), 1),
    pct_pairs_severe = round(ps$pct_of_pt_pairs[4], 1),
    pct_pairs_no_pt = round(ps$pct_of_all_pairs[5], 1),
    mean_origin_ratio = round(sum(o$ratio[r] * w[r]) / sum(w[r]), 2),
    pct_residents_no_pt = round(100 * sum(w[o$no_pt]) / sum(w), 1),
    pct_residents_high_priority = round(100 * sum(w[pr %in% hp]) / sum(w), 1),
    pct_residents_no_timetable_data = round(100 * sum(w[pr %in% "No timetable data"]) / sum(w), 1),
    morans_i = round(unname(attr(o, "moran")$estimate[1]), 3),
    jobs_pt_vs_car_60min = round(acc, 3)
  )
  cbind(out, cov[, c("pt_coverage_pct", "car_coverage_pct", "pt_reached_pct")])
}

#' Compare cities
#' @param runs A named list of [pc_run()] / [pc_run_city()] results.
#' @return A data.frame with one row per city (see [pc_city_summary()]).
#' @export
#' @examples
#' o <- pc_typology(pc_origins(livorno$od, livorno$cells, livorno$area), livorno$stops)
#' run <- list(area = livorno$area, departure = livorno$departure, od = livorno$od,
#'             origins = o, cells = livorno$cells)
#' cmp <- pc_compare_cities(list(Livorno = run))
#' cmp[, c("city", "pct_pairs_comparable", "pct_residents_high_priority")]
pc_compare_cities <- function(runs) {
  nm <- if (is.null(names(runs))) rep(NA_character_, length(runs)) else names(runs)
  do.call(rbind, Map(function(r, n) {
    own <- attr(r$area, "name", exact = TRUE)
    pc_city_summary(r, if (!is.null(own)) own else n)
  }, runs, nm))
}
