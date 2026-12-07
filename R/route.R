#' Build (or load) the r5r routing network
#'
#' Copies the OSM `.pbf` and GTFS `.zip` files into `dir` and builds the r5r
#' network there; an existing `network.dat` is reused. Java memory must be set
#' before rJava starts, so call this before anything else that loads r5r.
#'
#' @param dir Network folder.
#' @param pbf OSM `.pbf` for the street network. A file clipped to the region
#'   builds much faster than a whole country or province extract.
#' @param gtfs Character vector of GTFS `.zip` files.
#' @param memory Java heap, for example `"16G"`. Default `"16G"`.
#' @param overwrite Rebuild even if `network.dat` exists. Default `FALSE`.
#' @return An r5r network object.
#' @export
#' @examples
#' \dontrun{
#' # needs Java 21; builds the r5r network (about a minute for a city)
#' pbf <- pc_osm_download(livorno$area)
#' gtfs <- pc_find_gtfs(livorno$area)$path
#' net <- pc_network(file.path(tempdir(), "network"), pbf, gtfs)
#' }
pc_network <- function(dir, pbf, gtfs, memory = "16G", overwrite = FALSE) {
  if (!is.null(memory)) options(java.parameters = paste0("-Xmx", memory))
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  for (f in c(pbf, gtfs)) {
    to <- file.path(dir, basename(f))
    if (!file.exists(to)) file.copy(f, to)
  }
  suppressMessages(r5r::build_network(dir, overwrite = overwrite))
}

#' Route all origin-destination pairs by car and by public transport
#'
#' PT time is the fastest trip that leaves home within the first `pt_window`
#' minutes after `departure`, counted from the moment of leaving home, which is
#' how r5r's detailed itineraries (and the reference study) measure it: a
#' commuter is assumed to time their departure, not to wait at home. With
#' `pt_window = 1` the trip leaves exactly at `departure` and includes any wait
#' for the first service. Car times are by default routed in reverse, from each
#' destination to all origins, which needs far fewer searches when there are
#' fewer destinations than origins (car times are treated as symmetric; one-way
#' streets and turn restrictions make them differ by a minute or so). Origins
#' are processed in chunks that are written to `out_dir` as they finish, so an
#' interrupted run resumes where it stopped.
#'
#' @param network Output of [pc_network()].
#' @param cells Output of [pc_cells()].
#' @param departure POSIXct departure time (a weekday covered by all feeds).
#' @param max_walk_time,max_trip_duration,max_rides PT limits (15 min,
#'   90 min, 3 boardings in the reference study).
#'   Defaults: `max_walk_time = 15`, `max_trip_duration = 90`, `max_rides = 3`.
#' @param pt_window Minutes after `departure` within which the PT trip may
#'   leave (10, the r5r default for itineraries, in the reference study).
#' @param max_car_time Car search limit in minutes (free-flow). Default `90`.
#' @param car_direction `"reverse"` (destinations to origins, fewer searches)
#'   or `"forward"` (origins to destinations, as in the reference study). Default `"reverse"`.
#' @param breakdown If `TRUE` (default) PT times are split into access, wait,
#'   ride, transfer and egress time plus the number of boardings (needed by
#'   [pc_drivers()]). `FALSE` routes PT with the plain travel-time matrix.
#' @param out_dir Folder for the chunk files. `NULL` keeps everything in
#'   memory.
#' @param chunk Origins per chunk. Default `500`.
#' @param n_threads Threads for r5r. Default `Inf`.
#' @return A data.table with one row per pair reachable by car: `from_id`,
#'   `to_id`, `car_time`, `pt_time` (NA without a PT itinerary) and, with
#'   `breakdown`, `access_time`, `wait_time`, `ride_time`, `transfer_time`,
#'   `egress_time`, `n_rides`.
#' @export
#' @examples
#' \dontrun{
#' od <- pc_route(net, livorno$cells, livorno$departure)
#' }
#' # the result for Livorno, shipped with the package
#' head(livorno$od)
pc_route <- function(network, cells, departure, max_walk_time = 15, max_trip_duration = 90, max_rides = 3,
                     pt_window = 10L, max_car_time = 90, car_direction = c("reverse", "forward"), breakdown = TRUE,
                     out_dir = NULL, chunk = 500, n_threads = Inf) {
  car_direction <- match.arg(car_direction)
  pt_window <- max(1L, as.integer(pt_window))
  O <- cells$origins; D <- cells$destinations
  O$id <- as.character(O$id); D$id <- as.character(D$id)
  # the breakdown returns one row per departure minute: keep chunks small enough for memory
  if (breakdown && pt_window > 1) chunk <- max(25L, as.integer(chunk / pt_window * 2))
  idx <- split(seq_len(nrow(O)), ceiling(seq_len(nrow(O)) / chunk))
  if (!is.null(out_dir)) dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  car_ttm <- function(from, to) {
    x <- data.table::as.data.table(r5r::travel_time_matrix(
      network, origins = from, destinations = to, mode = "CAR", departure_datetime = departure,
      time_window = 1L, max_trip_duration = max_car_time, n_threads = n_threads, progress = FALSE))
    data.table::setnames(x, "travel_time_p50", "car_time")
    x
  }
  car_all <- NULL
  if (car_direction == "reverse") {
    fc <- if (!is.null(out_dir)) file.path(out_dir, "car_reverse.rds") else NULL
    if (!is.null(fc) && file.exists(fc)) {
      car_all <- data.table::as.data.table(readRDS(fc))
    } else {
      t1 <- Sys.time()
      car_all <- car_ttm(D, O)
      data.table::setnames(car_all, c("from_id", "to_id"), c("to_id", "from_id"))
      car_all[, `:=`(from_id = as.integer(from_id), to_id = as.integer(to_id))]
      if (!is.null(fc)) pc_save_rds(car_all, fc)
      cli::cli_alert_info("car times: {nrow(D)} searches from the workplace blocks, {pc_elapsed(t1)}")
    }
    data.table::setkeyv(car_all, "from_id")
  }
  res <- vector("list", length(idx))
  todo <- if (is.null(out_dir)) length(idx) else sum(!file.exists(file.path(out_dir, sprintf("od_%04d.rds", seq_along(idx)))))
  # a progress bar with a time estimate in interactive sessions, one line per chunk otherwise (logs)
  bar <- interactive() && todo > 0
  if (bar) cli::cli_progress_bar("PT trips", total = length(idx), clear = TRUE,
                                format = "PT trips {cli::pb_bar} {cli::pb_current}/{cli::pb_total} chunks | {cli::pb_eta_str}")
  done <- 0L
  t0 <- Sys.time()
  for (i in seq_along(idx)) {
    f <- if (!is.null(out_dir)) file.path(out_dir, sprintf("od_%04d.rds", i)) else NULL
    if (!is.null(f) && file.exists(f)) { res[[i]] <- data.table::as.data.table(readRDS(f)); if (bar) cli::cli_progress_update(); next }
    o <- O[idx[[i]], ]
    if (car_direction == "reverse") {
      car <- car_all[list(as.integer(o$id)), nomatch = NULL]
    } else {
      car <- car_ttm(o, D)
      car[, `:=`(from_id = as.integer(from_id), to_id = as.integer(to_id))]
    }
    if (breakdown) {
      pt <- data.table::as.data.table(r5r::expanded_travel_time_matrix(
        network, origins = o, destinations = D, mode = c("WALK", "TRANSIT"), departure_datetime = departure,
        time_window = pt_window, breakdown = TRUE, max_walk_time = max_walk_time, max_trip_duration = max_trip_duration,
        max_rides = max_rides, n_threads = n_threads, progress = FALSE))
      keep <- c("from_id", "to_id", "access_time", "wait_time", "ride_time", "transfer_time", "egress_time", "n_rides", "total_time")
      pt <- pt[, intersect(keep, names(pt)), with = FALSE]
      pt <- pt[pt[, .I[which.min(total_time)], by = c("from_id", "to_id")]$V1]   # best departure minute
      data.table::setnames(pt, "total_time", "pt_time")
    } else {
      pt <- data.table::as.data.table(r5r::travel_time_matrix(
        network, origins = o, destinations = D, mode = c("WALK", "TRANSIT"), departure_datetime = departure,
        time_window = pt_window, percentiles = 1L, max_walk_time = max_walk_time, max_trip_duration = max_trip_duration,
        max_rides = max_rides, n_threads = n_threads, progress = FALSE))
      data.table::setnames(pt, grep("^travel_time", names(pt), value = TRUE)[1], "pt_time")
    }
    pt[, `:=`(from_id = as.integer(from_id), to_id = as.integer(to_id))]
    x <- merge(car, pt, by = c("from_id", "to_id"), all.x = TRUE)
    if (!is.null(f)) pc_save_rds(x, f)
    res[[i]] <- x
    done <- done + 1L
    if (bar) cli::cli_progress_update() else {
      el <- as.numeric(difftime(Sys.time(), t0, units = "mins"))
      left <- el / done * (length(idx) - i)
      cli::cli_alert_info("PT trips: chunk {i}/{length(idx)}, {round(el, 1)} min elapsed, about {round(left)} min left")
    }
  }
  data.table::rbindlist(res, use.names = TRUE, fill = TRUE)
}

#' Congestion factors of the Poznan reference study
#'
#' Ratio of TomTom 07:00 travel times to r5r free-flow car times, by road
#' distance band (stratified sample of 2,099 pairs, November 2025).
#' @return data.frame with `lower_km`, `upper_km`, `k`.
#' @export
#' @examples
#' pc_congestion_poznan()
pc_congestion_poznan <- function() {
  data.frame(lower_km = c(0, 5, 10, 15, 20, 30), upper_km = c(5, 10, 15, 20, 30, Inf),
             k = c(0.985, 1.150, 1.250, 1.229, 1.170, 1.155))
}

#' Scale car times to peak traffic
#'
#' r5r car times assume free-flow speeds. They are multiplied by a factor `k`
#' that can depend on the distance between origin and destination: road
#' distance is approximated as straight-line distance times `circuity`.
#'
#' @param od Output of [pc_route()].
#' @param cells Output of [pc_cells()].
#' @param factors `NULL` (no scaling), a single number, or a data.frame with
#'   `lower_km`, `upper_km`, `k` (see [pc_congestion_poznan()]).
#' @param circuity Road distance / straight-line distance. Default `1.3`.
#' @return `od` with `euclid_km` and `car_time_cal`.
#' @export
#' @examples
#' od <- livorno$od[, c("from_id", "to_id", "car_time", "pt_time")]
#' od <- pc_congestion(od, livorno$cells, factors = pc_congestion_poznan())
#' summary(od$car_time_cal / od$car_time)
pc_congestion <- function(od, cells, factors = NULL, circuity = 1.3) {
  od <- data.table::copy(od)
  O <- data.table::data.table(from_id = as.integer(cells$origins$id), ox = cells$origins$x, oy = cells$origins$y)
  D <- data.table::data.table(to_id = as.integer(cells$destinations$id), dx = cells$destinations$x, dy = cells$destinations$y)
  od <- merge(merge(od, O, by = "from_id"), D, by = "to_id")
  od[, euclid_km := sqrt((ox - dx)^2 + (oy - dy)^2) / 1000]
  od[, c("ox", "oy", "dx", "dy") := NULL]
  if (is.null(factors)) {
    od[, car_time_cal := car_time]
  } else if (is.numeric(factors)) {
    od[, car_time_cal := car_time * factors[1]]
  } else {
    b <- findInterval(od$euclid_km * circuity, c(factors$lower_km, Inf), rightmost.closed = TRUE)
    b[b < 1] <- 1; b[b > nrow(factors)] <- nrow(factors)
    od[, car_time_cal := car_time * factors$k[b]]
  }
  od
}
utils::globalVariables(c("ox", "oy", "dx", "dy", ".I", "V1"))

# major version of the Java that r5r will find (JAVA_HOME first, then the PATH); NA if none
pc_java_version <- function() {
  jh <- Sys.getenv("JAVA_HOME")
  java <- if (nzchar(jh)) file.path(jh, "bin", if (.Platform$OS.type == "windows") "java.exe" else "java") else ""
  if (!nzchar(java) || !file.exists(java)) java <- Sys.which("java")
  if (!nzchar(java)) return(NA_integer_)
  v <- tryCatch(suppressWarnings(system2(java, "-version", stdout = TRUE, stderr = TRUE)), error = function(e) character(0))
  m <- regmatches(v, regexpr('version "[0-9]+', v))
  if (!length(m)) return(NA_integer_)
  as.integer(sub('version "', "", m[1]))   # "1.8.0" (Java 8) gives 1
}
