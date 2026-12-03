# read selected GTFS tables from a .zip or a folder
pc_gtfs_read <- function(gtfs, tables, select = NULL) {
  if (dir.exists(gtfs)) {
    src <- gtfs
  } else {
    src <- tempfile("gtfs"); dir.create(src)
    have <- utils::unzip(gtfs, list = TRUE)$Name
    want <- intersect(paste0(tables, ".txt"), basename(have))
    utils::unzip(gtfs, files = have[basename(have) %in% want], exdir = src, junkpaths = TRUE)
    on.exit(unlink(src, recursive = TRUE))
  }
  out <- lapply(tables, function(t) {
    f <- file.path(src, paste0(t, ".txt"))
    if (!file.exists(f)) return(NULL)
    sel <- select[[t]]
    hdr <- names(data.table::fread(f, nrows = 0, encoding = "UTF-8"))
    sel <- if (is.null(sel)) NULL else intersect(sel, hdr)
    data.table::fread(f, select = sel, colClasses = "character", encoding = "UTF-8")
  })
  stats::setNames(out, tables)
}

# service_ids running on a date
pc_active_services <- function(cal, cd, date) {
  d <- as.integer(format(as.Date(date), "%Y%m%d"))
  wd <- c("sunday", "monday", "tuesday", "wednesday", "thursday", "friday", "saturday")[as.POSIXlt(as.Date(date))$wday + 1]
  act <- character(0)
  if (!is.null(cal) && nrow(cal)) {
    di <- function(x) as.integer(gsub("-", "", x, fixed = TRUE))     # some feeds write YYYY-MM-DD
    act <- cal$service_id[di(cal$start_date) <= d & di(cal$end_date) >= d & cal[[wd]] == "1"]
  }
  if (!is.null(cd) && nrow(cd)) {
    cdd <- cd[as.integer(gsub("-", "", cd$date, fixed = TRUE)) == d]
    act <- union(setdiff(act, cdd$service_id[cdd$exception_type == "2"]), cdd$service_id[cdd$exception_type == "1"])
  }
  act
}

#' PT stops with daily departures
#'
#' Reads the GTFS feeds, counts departures at each stop on the routing date
#' (trips whose service runs that day), and flags rail-like stops (tram,
#' metro, rail; GTFS route types 0-2, 100-199, 400-405, 900-906).
#'
#' @param gtfs Character vector of GTFS `.zip` files (or unzipped folders).
#' @param date Date of the routing day.
#' @param area A [pc_area()] object; stops outside the region (+2 km) are
#'   dropped.
#' @return sf points (area CRS) with `stop_id`, `feed`, `n_departures`,
#'   `is_rail`.
#' @export
#' @examples
#' # departures at the stops of Livorno on the routing day
#' head(livorno$stops)
#' \dontrun{
#' stops <- pc_stops(gtfs, as.Date(livorno$departure), livorno$area)
#' }
pc_stops <- function(gtfs, date, area) {
  bb <- pc_bbox_ll(area, buffer = 2000)
  rail_types <- c(0:2, 100:199, 400:405, 900:906)
  out <- lapply(gtfs, function(g) {
    t <- pc_gtfs_read(g, c("stops", "routes", "trips", "stop_times", "calendar", "calendar_dates"),
                      select = list(stops = c("stop_id", "stop_lat", "stop_lon", "location_type"),
                                    routes = c("route_id", "route_type"), trips = c("trip_id", "route_id", "service_id"),
                                    stop_times = c("trip_id", "stop_id")))
    s <- t$stops
    s <- s[!is.na(suppressWarnings(as.numeric(s$stop_lon)))]
    s[, `:=`(stop_lon = as.numeric(stop_lon), stop_lat = as.numeric(stop_lat))]
    s <- s[stop_lon >= bb[1] & stop_lon <= bb[3] & stop_lat >= bb[2] & stop_lat <= bb[4]]
    if ("location_type" %in% names(s)) s <- s[is.na(location_type) | location_type %in% c("", "0")]
    act <- pc_active_services(t$calendar, t$calendar_dates, date)
    tr <- t$trips
    if (!length(act)) {
      warning(basename(g), ": no service on ", date, "; departures averaged over service_ids")
      w <- 1 / data.table::uniqueN(tr$service_id)
    } else {
      tr <- tr[service_id %in% act]; w <- 1
    }
    st <- t$stop_times[trip_id %in% tr$trip_id, .(n_departures = .N * w), by = "stop_id"]
    rr <- merge(tr[, c("trip_id", "route_id")], t$routes, by = "route_id")
    rail_trips <- rr$trip_id[as.integer(rr$route_type) %in% rail_types]
    rail_stops <- unique(t$stop_times[trip_id %in% rail_trips]$stop_id)
    s <- merge(s, st, by = "stop_id", all.x = TRUE)
    s[is.na(n_departures), n_departures := 0]
    s[, `:=`(is_rail = stop_id %in% rail_stops, feed = basename(g))]
    s[, c("stop_id", "feed", "stop_lon", "stop_lat", "n_departures", "is_rail")]
  })
  s <- data.table::rbindlist(out)
  s[, stop_id := paste(feed, stop_id, sep = ":")]
  sf::st_transform(sf::st_as_sf(as.data.frame(s), coords = c("stop_lon", "stop_lat"), crs = 4326), area$crs)
}
utils::globalVariables(c("stop_lon", "stop_lat", "location_type", "feed"))
