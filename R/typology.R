#' Local clusters of uncompetitive PT and the investment priority typology
#'
#' Following the reference study: local Moran's I (k nearest neighbours) on the
#' job-weighted origin ratio; origins in High-High clusters (PT least
#' competitive among similarly uncompetitive neighbours) and origins without
#' any PT itinerary enter the typology. Each is described by its residents,
#' distance to the nearest stop and the departures at that stop:
#'
#' * High priority - no nearby stop: populated, stop 600 m or more away;
#' * High priority - infrequent service: populated, stop within 600 m but low
#'   frequency (or no PT itinerary at all);
#' * Medium priority: populated, stop 300-600 m, medium or high frequency;
#' * Unexplained car dominance: populated, stop within 300 m, medium or high
#'   frequency;
#' * Low priority: below the population threshold;
#' * No timetable data: the nearest timetable stop is 600 m or more away, but a
#'   stop mapped in OpenStreetMap lies within 600 m and no timetable stop is
#'   near it, so service probably exists and is missing from the GTFS data
#'   (only with `osm_stops`). Their ratios reflect the missing data, so these
#'   cells are left out of the local Moran's I, [pc_drivers()] and [pc_gwr()],
#'   and they are not counted as high priority, whatever their population.
#'
#' @param origins Output of [pc_origins()].
#' @param stops Output of [pc_stops()].
#' @param pop_reference Populations defining the "populated" threshold
#'   (default: the origins' own); [pc_run()] passes all populated grid cells of
#'   the region, as in the reference study.
#' @param pop_quantile Quantile of `pop_reference` used as the threshold. Default `0.8`.
#' @param k Neighbours for the LISA weights. Default `8`.
#' @param alpha Significance level of the local Moran's I. Default `0.05`.
#' @param dist_breaks Stop distance breaks (m). Default `c(300, 600, 1000)`.
#' @param freq_quantiles Quantiles of stop departures separating low, medium
#'   and high frequency. Default `c(0.25, 0.75)`.
#' @param osm_stops Optional output of [pc_osm_stops()]; [pc_run()] passes it.
#' @param match_m An OSM stop with a timetable stop within this distance (m)
#'   counts as covered by the timetables. Default `200`.
#' @return `origins` with `dist_to_stop_m`, `daily_departures`,
#'   `nearest_is_rail`, `dist_to_untimetabled_stop_m` and `timetable_gap` (with
#'   `osm_stops`), `access`, `frequency`, `lisa` and `priority` (NA
#'   outside the typology); attributes `summary` (cells and residents per
#'   class), `moran` (global Moran's I test) and `pop_threshold`.
#' @export
#' @examples
#' o <- pc_typology(pc_origins(livorno$od, livorno$cells, livorno$area), livorno$stops)
#' table(o$priority)
pc_typology <- function(origins, stops, pop_reference = NULL, pop_quantile = 0.8, k = 8, alpha = 0.05,
                        dist_breaks = c(300, 600, 1000), freq_quantiles = c(0.25, 0.75),
                        osm_stops = NULL, match_m = 200) {
  stops <- sf::st_transform(stops, sf::st_crs(origins))
  nn <- sf::st_nearest_feature(origins, stops)
  origins$dist_to_stop_m <- as.numeric(sf::st_distance(origins, stops[nn, ], by_element = TRUE))
  origins$daily_departures <- stops$n_departures[nn]
  origins$nearest_is_rail <- stops$is_rail[nn]
  q <- stats::quantile(stops$n_departures, freq_quantiles)
  origins$access <- cut(origins$dist_to_stop_m, c(-Inf, dist_breaks, Inf), right = FALSE,
                        labels = c("Good", "Moderate", "Poor", "Very poor"))
  origins$frequency <- factor(ifelse(origins$daily_departures == 0, "No service",
                              ifelse(origins$daily_departures < q[1], "Low",
                              ifelse(origins$daily_departures < q[2], "Medium", "High"))),
                              levels = c("No service", "Low", "Medium", "High"))
  # a stop mapped in OSM but absent from the timetables: missing data, not missing service
  origins$timetable_gap <- FALSE
  if (!is.null(osm_stops) && nrow(osm_stops)) {
    osm_stops <- sf::st_transform(osm_stops, sf::st_crs(origins))
    covered <- lengths(sf::st_is_within_distance(osm_stops, stops, match_m)) > 0
    gap <- osm_stops[!covered, ]
    origins$dist_to_untimetabled_stop_m <- if (nrow(gap)) {
      as.numeric(sf::st_distance(origins, gap[sf::st_nearest_feature(origins, gap), ], by_element = TRUE))
    } else Inf
    origins$timetable_gap <- origins$dist_to_stop_m >= dist_breaks[2] & origins$dist_to_untimetabled_stop_m < dist_breaks[2]
  }
  # LISA on origins with a ratio, leaving out those whose ratio reflects missing timetables
  s <- which(!origins$no_pt & !origins$timetable_gap)
  v <- origins$ratio[s]
  lw <- NULL
  origins$lisa <- "No PT itinerary"
  if (length(s) > k + 1 && stats::var(v) > 0) {
    xy <- sf::st_coordinates(origins[s, ])
    lw <- spdep::nb2listw(spdep::knn2nb(spdep::knearneigh(xy, k = k)), style = "W")
    lm <- spdep::localmoran(v, lw)
    lag <- spdep::lag.listw(lw, v); m <- mean(v); p <- lm[, 5]
    origins$lisa[s] <- ifelse(p < alpha & v > m & lag > m, "High-High", ifelse(p < alpha & v < m & lag < m, "Low-Low",
                       ifelse(p < alpha & v > m, "High-Low", ifelse(p < alpha, "Low-High", "Not significant"))))
  } else {
    warning("only ", length(s), " origins have a PT itinerary: too few for local Moran's I, ",
            "so the typology covers origins without PT only")
    origins$lisa[s] <- "Not significant"
  }
  # classes
  if (is.null(pop_reference)) pop_reference <- origins$pop
  thr <- stats::quantile(pop_reference, pop_quantile, na.rm = TRUE)
  populated <- origins$pop >= thr
  acc <- as.character(origins$access); fr <- as.character(origins$frequency)
  cls <- ifelse(!populated, "Low priority",
         ifelse(acc %in% c("Poor", "Very poor"), "High priority - no nearby stop",
         ifelse(origins$no_pt | fr %in% c("No service", "Low"), "High priority - infrequent service",
         ifelse(acc == "Moderate", "Medium priority",
         "Unexplained car dominance"))))
  origins$lisa[origins$timetable_gap] <- "No timetable data"
  cls[origins$timetable_gap] <- "No timetable data"
  inside <- origins$lisa %in% c("High-High", "No PT itinerary", "No timetable data")
  lv <- c("High priority - no nearby stop", "High priority - infrequent service", "Medium priority",
          "Unexplained car dominance", "Low priority", "No timetable data")
  origins$priority <- factor(ifelse(inside, cls, NA), levels = lv)
  tab <- as.data.frame(stats::aggregate(origins$pop[inside], list(priority = origins$priority[inside]),
                                        function(z) c(cells = length(z), residents = sum(z))))
  tab <- data.frame(priority = tab$priority, cells = tab$x[, "cells"], residents = round(tab$x[, "residents"]))
  attr(origins, "summary") <- tab
  attr(origins, "moran") <- if (!is.null(lw)) spdep::moran.test(v, lw) else list(estimate = c(NA_real_))
  attr(origins, "pop_threshold") <- unname(thr)
  origins
}
