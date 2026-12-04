# Offline tests of the automatic choices: commuting-area split, timetable selection, stops,
# models, cache keys and the reuse of a previous run's inputs. Inputs are small synthetic
# files placed in a temporary cache, so nothing is downloaded.

utm <- 32633                                   # UTM 33N; easting 500 km = 15 E
sq <- function(cx, cy, half) {                 # square in km around (cx, cy), in metres
  x0 <- 500000 + cx * 1000; y0 <- 5760000 + cy * 1000; h <- half * 1000
  sf::st_polygon(list(rbind(c(x0 - h, y0 - h), c(x0 + h, y0 - h), c(x0 + h, y0 + h), c(x0 - h, y0 + h), c(x0 - h, y0 - h))))
}
ll <- function(...) sf::st_transform(sf::st_sfc(..., crs = utm), 4326)

# Municipalities: big city A, bordering smaller city C, smaller city B 30 km away, and three
# ring municipalities: one by A, one by B, one in between (pulled to A, the larger city).
fake_lau <- function(cache) {
  dir.create(file.path(cache, "eurostat"), recursive = TRUE, showWarnings = FALSE)
  lau <- sf::st_sf(LAU_ID = c("A", "C", "B", "mA", "mB", "mMid"),
                   LAU_NAME = c("Acity", "Ccity", "Bcity", "NearA", "NearB", "Between"),
                   POP_2021 = c(500000, 40000, 80000, 5000, 5000, 5000),
                   AREA_KM2 = c(100, 16, 36, 36, 36, 36),
                   geometry = ll(sq(0, 0, 5), sq(7, 0, 2), sq(30, 0, 3), sq(-11, 0, 3), sq(39, 0, 3), sq(15, 10, 3)))
  sf::st_write(lau, file.path(cache, "eurostat", "LAU_RG_01M_2021_4326.gpkg"), quiet = TRUE)
  lau
}

test_that("a shared commuting area is split between its cities", {
  cache <- file.path(tempdir(), "split_test"); unlink(cache, recursive = TRUE)
  lau <- fake_lau(cache)
  fua <- sf::st_sf(geometry = sf::st_transform(sf::st_buffer(sf::st_union(sf::st_transform(lau, utm)), 500), 4326))
  city <- function(i) lau[i, "LAU_NAME"]
  # the largest city keeps its ring, the municipality in between, the bordering city and the
  # smaller city itself, but not the municipality pulled to the smaller city
  a <- ptcompeteR:::pc_split_fua(city(1), fua, lau[2:3, "LAU_NAME"], cache)
  expect_setequal(a$dropped, "NearB")
  expect_equal(a$kept_n, 5)
  # the smaller city keeps only itself and its own neighbour
  b <- ptcompeteR:::pc_split_fua(city(3), fua, lau[1:2, "LAU_NAME"], cache)
  expect_setequal(b$dropped, c("Acity", "Ccity", "NearA", "Between"))
  expect_equal(b$kept_n, 2)
  expect_equal(b$km2, 72)
  # the bordering smaller city goes with the big one
  expect_true("Ccity" %in% b$dropped)
})

# a GTFS zip with stops on a grid around (cx, cy) km, one route of `type`, service from..to
fake_feed <- function(path, n, cx, cy, spread_km, type = 3, from = Sys.Date() - 30, to = Sys.Date() + 200, seed = 1) {
  set.seed(seed)
  d <- tempfile("feed"); dir.create(d)
  xy <- sf::st_coordinates(ll(sf::st_multipoint(cbind(500000 + (cx + stats::runif(n, -spread_km, spread_km)) * 1000,
                                                      5760000 + (cy + stats::runif(n, -spread_km, spread_km)) * 1000))))
  ids <- paste0("s", seq_len(n))
  utils::write.csv(data.frame(stop_id = ids, stop_name = ids, stop_lat = round(xy[, 2], 6), stop_lon = round(xy[, 1], 6)),
                   file.path(d, "stops.txt"), row.names = FALSE, quote = FALSE)
  writeLines(c("route_id,route_type", paste0("r1,", type)), file.path(d, "routes.txt"))
  writeLines(c("route_id,service_id,trip_id", "r1,wk,t1", "r1,wk,t2", "r1,wk,t3"), file.path(d, "trips.txt"))
  st <- expand.grid(trip = c("t1", "t2", "t3"), seq = seq_len(n), stringsAsFactors = FALSE)
  st$time <- sprintf("%02d:%02d:00", 6 + match(st$trip, c("t1", "t2", "t3")), st$seq %% 60)
  utils::write.csv(data.frame(trip_id = st$trip, arrival_time = st$time, departure_time = st$time, stop_id = ids[st$seq],
                              stop_sequence = st$seq), file.path(d, "stop_times.txt"), row.names = FALSE, quote = FALSE)
  writeLines(c("service_id,monday,tuesday,wednesday,thursday,friday,saturday,sunday,start_date,end_date",
               sprintf("wk,1,1,1,1,1,0,0,%s,%s", format(from, "%Y%m%d"), format(to, "%Y%m%d"))), file.path(d, "calendar.txt"))
  writeLines("service_id,date,exception_type", file.path(d, "calendar_dates.txt"))
  writeLines(c("agency_id,agency_name,agency_url,agency_timezone", "a,Test,https://example.org,Europe/Warsaw"),
             file.path(d, "agency.txt"))
  zip::zip(path, files = list.files(d), root = d)
  unlink(d, recursive = TRUE)
  path
}

test_that("timetables: duplicates, tiny, outdated and distant feeds are dropped; rail is kept", {
  cache <- file.path(tempdir(), "gtfs_test"); unlink(cache, recursive = TRUE)
  g <- file.path(cache, "gtfs"); dir.create(g, recursive = TRUE)
  area <- pc_area(sf::st_sfc(sq(0, 0, 3), crs = utm), sf::st_sfc(sq(0, 0, 15), crs = utm))
  fake_feed(file.path(g, "mdb_1.zip"), 60, 0, 0, 2.5)                           # city buses, mostly in the core
  file.copy(file.path(g, "mdb_1.zip"), file.path(g, "mdb_2.zip"))               # the same data listed twice
  fake_feed(file.path(g, "mdb_3.zip"), 3, 0, 0, 10, type = 2, seed = 3)         # rail: 3 stations
  fake_feed(file.path(g, "mdb_4.zip"), 4, 5, 5, 3, seed = 4)                    # a tiny bus feed
  fake_feed(file.path(g, "mdb_5.zip"), 40, 0, 0, 10, from = Sys.Date() - 800, to = Sys.Date() - 400, seed = 5)  # outdated
  fake_feed(file.path(g, "mdb_6.zip"), 40, 80, 0, 5, seed = 6)                  # a neighbouring region
  bb <- sf::st_bbox(sf::st_transform(area$region, 4326))
  catalogue <- data.frame(mdb_source_id = 1:6, data_type = "gtfs", status = "active", location.country_code = "ZZ",
                          provider = c("City buses", "City buses (copy)", "Rail", "Tiny", "Old buses", "Elsewhere"),
                          location.municipality = "", urls.latest = "https://example.org/x.zip", urls.direct_download = "",
                          urls.authentication_type = 0, urls.authentication_info = "",
                          location.bounding_box.minimum_longitude = bb[["xmin"]] - 0.1,
                          location.bounding_box.maximum_longitude = bb[["xmax"]] + c(0.1, 0.1, 0.1, 0.1, 0.1, 1.5),
                          location.bounding_box.minimum_latitude = bb[["ymin"]] - 0.1,
                          location.bounding_box.maximum_latitude = bb[["ymax"]] + 0.1)
  data.table::fwrite(catalogue, file.path(g, "mobility_database_sources.csv"))
  r <- suppressMessages(suppressWarnings(pc_find_gtfs(area, cache, countries = "ZZ")))
  expect_setequal(r$provider, c("City buses", "Rail"))
  expect_true(all(file.exists(r$path)))
})

test_that("an outdated city network is reported with its publisher's link", {
  cache <- file.path(tempdir(), "gtfs_old_test"); unlink(cache, recursive = TRUE)
  g <- file.path(cache, "gtfs"); dir.create(g, recursive = TRUE)
  area <- pc_area(sf::st_sfc(sq(0, 0, 3), crs = utm), sf::st_sfc(sq(0, 0, 15), crs = utm))
  fake_feed(file.path(g, "mdb_1.zip"), 60, 0, 0, 2.5, from = Sys.Date() - 800, to = Sys.Date() - 400)  # city, outdated
  fake_feed(file.path(g, "mdb_3.zip"), 3, 0, 0, 10, type = 2, seed = 3)                               # rail, current
  bb <- sf::st_bbox(sf::st_transform(area$region, 4326))
  catalogue <- data.frame(mdb_source_id = c(1, 3), data_type = "gtfs", status = "active", location.country_code = "ZZ",
                          provider = c("City buses", "Rail"), location.municipality = "",
                          urls.latest = "", urls.direct_download = c("https://example.org/city.zip", "https://example.org/rail.zip"),
                          urls.authentication_type = 0, urls.authentication_info = "",
                          location.bounding_box.minimum_longitude = bb[["xmin"]] - 0.01,
                          location.bounding_box.maximum_longitude = bb[["xmax"]] + 0.01,
                          location.bounding_box.minimum_latitude = bb[["ymin"]] - 0.01,
                          location.bounding_box.maximum_latitude = bb[["ymax"]] + 0.01)
  data.table::fwrite(catalogue, file.path(g, "mobility_database_sources.csv"))
  # default: the city's last timetable is moved forward by whole weeks into the current period
  w <- capture_warnings(r <- suppressMessages(pc_find_gtfs(area, cache, countries = "ZZ")))
  expect_equal(nrow(r), 2)
  expect_equal(sum(r$shifted), 1)
  expect_true(any(grepl("last timetable is used", w) & grepl("example.org/city.zip", w, fixed = TRUE)))
  s <- r[r$shifted, ]
  expect_true(s$to >= Sys.Date())
  rg <- as.Date(ptcompeteR:::pc_gtfs_range(s$path), origin = "1970-01-01")
  expect_equal(rg, c(s$from, s$to))
  expect_equal(as.numeric(s$from - (Sys.Date() - 800)) %% 7, 0)          # days of the week kept
  day <- pc_pick_date(r$path)
  st <- pc_stops(r$path, day, area)
  expect_true(all(st$n_departures[!st$is_rail] == 3))                       # the city's buses run that day
  # the user's own current feed of the same network replaces the moved one
  own <- fake_feed(tempfile(fileext = ".zip"), 60, 0, 0, 2.5)
  expect_true(ptcompeteR:::pc_superseded(s$path, own))
  expect_false(ptcompeteR:::pc_superseded(s$path, file.path(g, "mdb_3.zip")))
  # shift_outdated = FALSE: dropped, with a warning naming the link
  unlink(list.files(g, "^(clip|shift)_", full.names = TRUE))
  w <- capture_warnings(r <- suppressMessages(pc_find_gtfs(area, cache, countries = "ZZ", shift_outdated = FALSE)))
  expect_equal(r$provider, "Rail")
  expect_true(any(grepl("own network is missing", w) & grepl("example.org/city.zip", w, fixed = TRUE)))
})

test_that("stops count departures on the routing day and mark rail", {
  f_bus <- fake_feed(tempfile(fileext = ".zip"), 12, 0, 0, 2)
  f_rail <- fake_feed(tempfile(fileext = ".zip"), 3, 0, 0, 2, type = 2, seed = 2)
  area <- pc_area(sf::st_sfc(sq(0, 0, 3), crs = utm), sf::st_sfc(sq(0, 0, 15), crs = utm))
  day <- Sys.Date() + 7; while (as.POSIXlt(day)$wday %in% c(0, 6)) day <- day + 1
  s <- pc_stops(c(f_bus, f_rail), day, area)
  expect_equal(nrow(s), 15)
  expect_true(all(s$n_departures == 3))              # three trips call at every stop
  expect_equal(sum(s$is_rail), 3)
  sunday <- day; while (as.POSIXlt(sunday)$wday != 0) sunday <- sunday + 1
  # a day without service falls back to the average service, with a warning
  w <- capture_warnings(s0 <- pc_stops(c(f_bus, f_rail), sunday, area))
  expect_length(w, 2)
  expect_true(all(grepl("no service", w)))
  expect_equal(nrow(s0), 15)
})

test_that("cache keys follow file contents, not file times", {
  f <- tempfile(); writeLines("timetable v1", f)
  k1 <- ptcompeteR:::pc_key(f)
  Sys.setFileTime(f, Sys.time() + 3600)              # re-downloaded, same content
  expect_equal(ptcompeteR:::pc_key(f), k1)
  writeLines("timetable v2", f)                      # new content
  expect_false(ptcompeteR:::pc_key(f) == k1)
})

test_that("a previous run's timetables are reused only while they run on its routing day", {
  f <- fake_feed(tempfile(fileext = ".zip"), 12, 0, 0, 2)
  expect_true(ptcompeteR:::pc_feeds_run_on(f, as.POSIXct(Sys.Date() + 10)))
  expect_false(ptcompeteR:::pc_feeds_run_on(f, as.POSIXct(Sys.Date() + 400)))
  expect_false(ptcompeteR:::pc_feeds_run_on(c(f, tempfile()), as.POSIXct(Sys.Date() + 10)))
})

test_that("the core city is left out of the municipal summary", {
  o <- suppressWarnings(pc_typology(pc_origins(livorno$od, livorno$cells, livorno$area), livorno$stops))
  u <- suppressMessages(pc_unit_summary(o, livorno$units, core = livorno$area$core))
  expect_false("Livorno" %in% u$LAU_NAME)
  expect_true(all(c("Collesalvetti", "Fauglia") %in% u$LAU_NAME))
  expect_true(all(u$residents > 1000))
})

test_that("drivers and coverage run on the example data", {
  skip_if_not_installed("spatialreg")
  o <- suppressWarnings(pc_typology(pc_origins(livorno$od, livorno$cells, livorno$area), livorno$stops))
  cv <- pc_coverage(o, livorno$stops, livorno$cells)
  expect_equal(cv$quality, "good")
  d <- suppressWarnings(suppressMessages(pc_drivers(o, R = 50)))
  expect_true(all(c("comparison", "impacts") %in% names(d)))
  expect_true("daily_departures" %in% rownames(d$impacts) || "daily_departures" %in% d$impacts[[1]])
})

test_that("a city listed with the wrong commuting area gets the one it lies in", {
  fuas <- sf::st_sf(URAU_CODE = c("X1F", "X2F"), URAU_NAME = c("FUA West", "FUA East"),
                    geometry = ll(sq(0, 0, 20), sq(100, 0, 20)))
  west <- sf::st_sf(URAU_NAME = "West", FUA_CODE = "X2F", geometry = ll(sq(0, 0, 3)))   # listed under East
  east <- sf::st_sf(URAU_NAME = "East", FUA_CODE = "X2F", geometry = ll(sq(100, 0, 3)))
  expect_message(f <- pc_fua_of_city(west, fuas[2, ], fuas), "lies in FUA West")
  expect_equal(f$URAU_NAME, "FUA West")
  expect_silent(f <- pc_fua_of_city(east, fuas[2, ], fuas))
  expect_equal(f$URAU_NAME, "FUA East")
  # a city in no FUA keeps what is listed
  nowhere <- sf::st_sf(URAU_NAME = "Far", FUA_CODE = "X1F", geometry = ll(sq(300, 0, 3)))
  expect_equal(pc_fua_of_city(nowhere, fuas[1, ], fuas)$URAU_NAME, "FUA West")
  # only cities inside the FUA count as sharing it
  expect_identical(pc_in_fua(rbind(west, east), fuas[2, ]), c(FALSE, TRUE))
})
