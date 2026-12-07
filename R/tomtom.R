#' TomTom API key set for this session
#'
#' City-specific car congestion factors ([pc_congestion_tomtom()]) need a key
#' for the TomTom Routing API (free for up to 2,500 requests a day at
#' <https://docs.tomtom.com/>). Set it once per session with
#' `options(ptcompeteR.tomtom_key = "...")`, or for every session in the
#' environment variable `TOMTOM_API_KEY` (e.g. in `~/.Renviron`, opened with
#' `usethis::edit_r_environ()`). The key is only sent to TomTom; ptcompeteR
#' never prints it or writes it to a file.
#' @return The key, or `NULL` when none is set.
#' @export
#' @examples
#' is.null(pc_tomtom_key())
pc_tomtom_key <- function() {
  k <- getOption("ptcompeteR.tomtom_key", Sys.getenv("TOMTOM_API_KEY"))
  if (is.null(k) || !nzchar(k)) NULL else as.character(k)
}

#' Congestion factors measured with TomTom for the study area
#'
#' Measures, for the city being studied, the factors that
#' [pc_congestion_poznan()] gives for Poznan: a sample of home-work pairs,
#' stratified by road distance, is sent to the TomTom Routing API for the car
#' travel time at the departure time (typical traffic of that weekday and hour),
#' and each band's factor is the median of the TomTom time divided by the r5r
#' free-flow car time of the same pair.
#'
#' Each pair is one request, so `n` requests are used from the key's daily
#' allowance. [pc_run()] and [pc_run_city()] save the factors with the run, so
#' a repeat run sends no requests.
#'
#' @param od Output of [pc_route()] (needs `car_time` in minutes).
#' @param cells Output of [pc_cells()].
#' @param departure POSIXct departure time. TomTom only predicts future trips:
#'   the same weekday and time of day in the coming weeks is used.
#' @param key TomTom API key; see [pc_tomtom_key()].
#' @param n Number of pairs (requests), spread evenly over the distance bands. Default `300`.
#' @param bands Road-distance band limits (km). Default `c(0, 5, 10, 15, 20, 30, Inf)`.
#' @param circuity Road distance / straight-line distance. Default `1.3`.
#' @param min_pairs Bands with fewer answered pairs take the median factor of
#'   all pairs. Default `5`.
#' @param seed Random seed for the sample. Default `1`.
#' @return A data.frame with `lower_km`, `upper_km`, `k` and `n` (answered
#'   pairs), usable as `factors` in [pc_congestion()]; the pairs with both
#'   times are in `attr(, "pairs")`.
#' @export
#' @examples
#' \dontrun{
#' options(ptcompeteR.tomtom_key = "your key")
#' f <- pc_congestion_tomtom(res$od, res$cells, res$departure)
#' f
#' }
pc_congestion_tomtom <- function(od, cells, departure, key = pc_tomtom_key(), n = 300,
                                 bands = c(0, 5, 10, 15, 20, 30, Inf), circuity = 1.3, min_pairs = 5, seed = 1) {
  if (is.null(key)) stop("no TomTom API key: set options(ptcompeteR.tomtom_key = \"...\") or the TOMTOM_API_KEY environment variable",
                         call. = FALSE)
  x <- pc_congestion(od[!is.na(od$car_time) & od$car_time > 0, c("from_id", "to_id", "car_time")], cells, NULL, circuity)
  x$band <- findInterval(x$euclid_km * circuity, bands, rightmost.closed = TRUE)
  x <- x[x$band >= 1 & x$band < length(bands)]
  if (!nrow(x)) stop("no pairs with a car time to measure")
  # an even share of the sample per band; bands with fewer pairs give their share to the others
  set.seed(seed)
  per <- table(factor(x$band, levels = seq_len(length(bands) - 1)))
  take <- rep(0L, length(per)); left <- n
  while (left > 0 && any(take < per)) {
    open <- which(take < per)
    if (left < length(open)) open <- open[seq_len(left)]
    add <- pmin(per[open] - take[open], max(1L, left %/% length(open)))
    take[open] <- take[open] + as.integer(add); left <- n - sum(take)
  }
  smp <- data.table::rbindlist(lapply(which(take > 0), function(b) {
    xb <- x[x$band == b]
    xb[sample.int(nrow(xb), take[b])]
  }))
  ll <- function(s, ids) {
    xy <- sf::st_coordinates(sf::st_transform(sf::st_geometry(s), 4326))
    xy[match(ids, s$id), , drop = FALSE]
  }
  o <- ll(cells$origins, smp$from_id); d <- ll(cells$destinations, smp$to_id)
  depart <- pc_tomtom_depart(departure)
  cli::cli_alert_info("measuring car congestion with TomTom: {nrow(smp)} pairs, {format(depart, '%A %H:%M')}")
  bar <- cli::cli_progress_bar("TomTom requests", total = nrow(smp), clear = TRUE)
  tt <- rep(NA_real_, nrow(smp)); fails <- character(0)
  for (i in seq_len(nrow(smp))) {
    r <- pc_tomtom_time(o[i, ], d[i, ], depart, key)
    if (is.numeric(r)) tt[i] <- r else fails <- c(fails, r)
    if (length(fails) >= 5 && all(is.na(tt[seq_len(i)]))) {
      cli::cli_progress_done(bar)
      stop("TomTom did not answer: ", fails[1], call. = FALSE)
    }
    cli::cli_progress_update(id = bar)
    Sys.sleep(0.2)                                   # stay under the free tier's requests per second
  }
  cli::cli_progress_done(bar)
  smp$tomtom_time <- tt / 60
  smp <- smp[!is.na(smp$tomtom_time)]
  if (nrow(smp) < min_pairs) stop("TomTom answered only ", nrow(smp), " requests: ", fails[1], call. = FALSE)
  smp$ratio <- smp$tomtom_time / smp$car_time
  all_k <- stats::median(smp$ratio)
  out <- data.frame(lower_km = utils::head(bands, -1), upper_km = bands[-1], k = all_k, n = 0L)
  for (b in seq_len(nrow(out))) {
    rb <- smp$ratio[smp$band == b]
    out$n[b] <- length(rb)
    if (length(rb) >= min_pairs) out$k[b] <- stats::median(rb)
  }
  out$k <- round(out$k, 3)
  if (length(fails)) message(length(fails), " TomTom requests failed (", fails[1], ")")
  attr(out, "pairs") <- as.data.frame(smp[, c("from_id", "to_id", "euclid_km", "car_time", "tomtom_time", "ratio")])
  attr(out, "departure") <- depart
  out
}

# the same weekday and time of day, at least a day ahead (TomTom predicts typical traffic only
# for future departures)
pc_tomtom_depart <- function(departure, now = Sys.time()) {
  d <- as.POSIXct(format(departure, "%Y-%m-%d %H:%M:%S"))
  while (d < now + 86400) d <- d + 7 * 86400
  d
}

# car travel time (seconds) of one pair at `depart` (local time of the origin), or an error text
pc_tomtom_time <- function(o, d, depart, key) {
  url <- sprintf("https://api.tomtom.com/routing/1/calculateRoute/%.6f,%.6f:%.6f,%.6f/json", o[2], o[1], d[2], d[1])
  r <- tryCatch(httr::GET(url, httr::timeout(30), query = list(
    key = key, travelMode = "car", routeType = "fastest", traffic = "true",
    departAt = format(depart, "%Y-%m-%dT%H:%M:%S"), computeTravelTimeFor = "all")),
    error = function(e) NULL)                          # never pass on the error text: it holds the URL with the key
  if (is.null(r)) return("no connection")
  if (httr::status_code(r) != 200) {
    return(switch(as.character(httr::status_code(r)), "403" = "key refused or daily limit reached (HTTP 403)",
                  "429" = "too many requests (HTTP 429)", paste0("HTTP ", httr::status_code(r))))
  }
  s <- tryCatch(jsonlite::fromJSON(httr::content(r, as = "text", encoding = "UTF-8"))$routes$summary, error = function(e) NULL)
  if (is.null(s) || !NROW(s)) return("no route")
  v <- if (!is.null(s$historicTrafficTravelTimeInSeconds)) s$historicTrafficTravelTimeInSeconds[1] else s$travelTimeInSeconds[1]
  if (is.null(v) || is.na(v)) "no route" else as.numeric(v)
}
