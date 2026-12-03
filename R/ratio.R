#' PT/car travel-time ratio per pair
#'
#' @param od Output of [pc_congestion()].
#' @return `od` with `ratio` (PT time / calibrated car time, NA without PT)
#'   and `ratio_class`: PT faster (< 1), comparable (1-1.5), moderate deficit
#'   (1.5-2), severe deficit (> 2), no PT itinerary.
#' @export
#' @examples
#' od <- livorno$od[, c("from_id", "to_id", "car_time", "pt_time")]
#' od <- pc_ratio(pc_congestion(od, livorno$cells, pc_congestion_poznan()))
#' table(od$ratio_class)
pc_ratio <- function(od) {
  od <- data.table::copy(od)
  if (!"car_time_cal" %in% names(od)) od[, car_time_cal := car_time]
  od[, ratio := pt_time / pmax(car_time_cal, 1)]
  od[, ratio_class := data.table::fcase(
    is.na(ratio), "No PT itinerary",
    ratio < 1, "PT faster",
    ratio <= 1.5, "Comparable",
    ratio <= 2, "Moderate deficit",
    default = "Severe deficit")]
  od
}

#' Summary of pairs by ratio class
#' @param od Output of [pc_ratio()].
#' @return data.frame with counts and shares (shares of pairs with a PT
#'   itinerary, and of all pairs) plus median PT and car times.
#' @export
#' @examples
#' pc_pair_summary(livorno$od)
pc_pair_summary <- function(od) {
  lv <- c("PT faster", "Comparable", "Moderate deficit", "Severe deficit", "No PT itinerary")
  n <- table(factor(od$ratio_class, levels = lv))
  withpt <- sum(n[1:4])
  out <- data.frame(class = lv, pairs = as.numeric(n),
                    pct_of_pt_pairs = c(100 * as.numeric(n[1:4]) / withpt, NA),
                    pct_of_all_pairs = 100 * as.numeric(n) / sum(n))
  attr(out, "median_pt_min") <- stats::median(od$pt_time, na.rm = TRUE)
  attr(out, "median_car_min") <- stats::median(od$car_time_cal[!is.na(od$pt_time)])
  out
}

#' Origin-level competitiveness
#'
#' Averages the pair ratios of each origin over its destinations reachable by
#' PT, weighted by the jobs at each destination (the unit of the typology and
#' of the regression in the reference study). Origins without any PT
#' itinerary get `no_pt = TRUE` and no ratio.
#'
#' @param od Output of [pc_ratio()].
#' @param cells Output of [pc_cells()].
#' @param area A [pc_area()] object (for distances to the centre).
#' Origins without any car connection to the destinations (islands without a
#' road link, gaps in the street network) cannot be compared and are returned
#' separately in the attribute `no_car`.
#'
#' @return sf points (area CRS) with `id`, `pop`, `ratio` (job-weighted),
#'   `no_pt`, `jobs_pt_pct` (share of car-reachable jobs also reachable by PT),
#'   `pt_time`, `car_time` (job-weighted means), the job-weighted PT itinerary
#'   descriptors `n_transfers`, `walk_share`, `wait_share` (if routed with
#'   breakdown), `dest_dist_centre_km` and `origin_dist_centre_km`.
#' @export
#' @examples
#' o <- pc_origins(livorno$od, livorno$cells, livorno$area)
#' summary(o$ratio)
pc_origins <- function(od, cells, area) {
  D <- data.table::data.table(to_id = as.integer(cells$destinations$id), jobs = cells$destinations$jobs,
                              dx = cells$destinations$x, dy = cells$destinations$y)
  cxy <- sf::st_coordinates(area$centre)
  D[, dest_dist_centre_km := sqrt((dx - cxy[1])^2 + (dy - cxy[2])^2) / 1000]
  x <- merge(od, D[, c("to_id", "jobs", "dest_dist_centre_km")], by = "to_id")
  bd <- all(c("access_time", "transfer_time", "egress_time", "wait_time", "n_rides") %in% names(x))
  if (bd) {
    x[, `:=`(n_transfers = pmax(n_rides - 1, 0), walk_share = (access_time + transfer_time + egress_time) / pt_time,
             wait_share = wait_time / pt_time)]
  }
  wm <- function(v, w) if (length(v)) sum(v * w) / sum(w) else NA_real_
  pt <- x[!is.na(ratio)]
  a <- pt[, c(list(ratio = wm(ratio, jobs), pt_time = wm(pt_time, jobs), car_time = wm(car_time_cal, jobs),
                   dest_dist_centre_km = wm(dest_dist_centre_km, jobs), n_dest_pt = .N, jobs_pt = sum(jobs)),
              if (bd) list(n_transfers = wm(n_transfers, jobs), walk_share = wm(walk_share, jobs),
                           wait_share = wm(wait_share, jobs))), by = "from_id"]
  allj <- x[, .(jobs_car = sum(jobs)), by = "from_id"]
  O <- data.table::data.table(from_id = as.integer(cells$origins$id), pop = cells$origins$pop,
                              ox = cells$origins$x, oy = cells$origins$y)
  O <- merge(merge(O, a, by = "from_id", all.x = TRUE), allj, by = "from_id", all.x = TRUE)
  # origins the car cannot reach (no road connection within the car limit) cannot be compared at all:
  # they are kept aside, not counted as "no PT"
  no_car <- O[is.na(jobs_car), c("from_id", "pop", "ox", "oy")]
  if (nrow(no_car)) {
    message(sprintf("%d origins (%.1f%% of residents) have no car connection to the city and are left out",
                    nrow(no_car), 100 * sum(no_car$pop) / sum(O$pop)))
  }
  O <- O[!is.na(jobs_car)]
  O[, no_pt := is.na(ratio)]
  O[, jobs_pt_pct := 100 * data.table::fcoalesce(jobs_pt, 0) / jobs_car]
  O[, origin_dist_centre_km := sqrt((ox - cxy[1])^2 + (oy - cxy[2])^2) / 1000]
  data.table::setnames(O, "from_id", "id")
  out <- sf::st_as_sf(as.data.frame(O), coords = c("ox", "oy"), crs = area$crs, remove = FALSE)
  attr(out, "no_car") <- as.data.frame(no_car)
  attr(out, "cell") <- attr(cells$origins, "cell")
  out
}
utils::globalVariables(c("dx", "dy", "jobs_pt", "jobs_car", "no_pt", "jobs_pt_pct", "origin_dist_centre_km"))
