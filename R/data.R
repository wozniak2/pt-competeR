#' Livorno: a complete automatic run, for examples
#'
#' The inputs and routing results of `pc_run_city("Livorno", "Italy")`, small
#' enough to ship with the package, so that every step after the routing can
#' be tried without Java or downloads. Livorno (Italy, about 150,000
#' residents) was drawn at random from the European cities of 150,000-500,000
#' residents. Recreate it with `data-raw/livorno.R` in the source package.
#'
#' @format A list:
#' \describe{
#'   \item{area}{The study area ([pc_area()]): Livorno and its Functional
#'     Urban Area, 252 km2.}
#'   \item{departure}{Routing day and time (a Thursday, 07:00).}
#'   \item{cells}{Residential cells (`origins`, 205 cells of 200 m),
#'     workplace blocks (`destinations`, 116 blocks of 400 m), and what they
#'     keep of residents and jobs (`kept`), as returned by [pc_cells()].}
#'   \item{od}{Every home-work pair (23,780): car and PT travel times, the
#'     parts of the PT trip, ratio and ratio class, as returned by
#'     [pc_route()], [pc_congestion()] and [pc_ratio()].}
#'   \item{stops}{PT stops in the region with their departures on the routing
#'     day ([pc_stops()]).}
#'   \item{network}{Motorways, main roads and railways for map backgrounds
#'     ([pc_osm_network()]).}
#'   \item{units}{Municipalities (Eurostat LAU 2021) with their summary
#'     ([pc_unit_summary()]).}
#'   \item{feeds}{Publishers of the timetables used.}
#' }
#' @source Derived from OpenStreetMap (© OpenStreetMap contributors, Open
#'   Database License), GHSL GHS-POP and GHS-BUILT (European Commission, CC BY
#'   4.0), Eurostat GISCO boundaries (© EuroGeographics), Eurostat urban audit
#'   employment, and GTFS timetables published by Autolinee Toscane and
#'   Trenitalia.
#' @examples
#' str(livorno, max.level = 1)
#' livorno$area
#' pc_pair_summary(livorno$od)
"livorno"
