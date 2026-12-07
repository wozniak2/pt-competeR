#' ptcompeteR: car and public transport route competitiveness for any city
#'
#' The workflow, one function per step:
#' 1. [pc_area()] core city and commuting region;
#' 2. [pc_grid()], [pc_population()], [pc_workplaces()] the 200 m surfaces
#'    (GHSL population, OSM buildings and points of interest, GHSL
#'    non-residential volume as fallback), with [pc_ghsl_download()] and
#'    [pc_osm_layers()] to fetch the inputs;
#' 3. [pc_cells()] origin and destination cells;
#' 4. [pc_network()], [pc_route()] car and PT travel times with r5r;
#' 5. [pc_congestion()] car times scaled to peak traffic;
#' 6. [pc_origins()] PT/car ratios per pair and per origin;
#' 7. [pc_stops()], [pc_typology()] LISA clusters and the five-class PT
#'    investment priority typology;
#' 8. [pc_drivers()] OLS, SEM and spatial Durbin models of the ratio.
#'
#' [pc_run()] chains all steps for one city.
#' @keywords internal
#' @importFrom data.table := .N .SD
"_PACKAGE"

.datatable.aware <- TRUE

utils::globalVariables(c(
  "access_time", "band", "car_time", "car_time_cal", "egress_time", "euclid_km", "from_id",
  "jobs", "k", "n_rides", "pt_time", "ratio", "ratio_class", "ride_time", "to_id",
  "total_time", "transfer_time", "wait_time", "travel_time_p50", "trip_id", "stop_id",
  "service_id", "route_id", "route_type", "n_departures", "exception_type", "date",
  "dest_dist_centre_km", "n_transfers", "walk_share", "wait_share", "pop", "cell_id",
  "draw_number", "departure_time", "routes", "lower_km", "upper_km", "x", "y", ".", "id"
))
