poznan_box <- function() {
  sf::st_sfc(sf::st_polygon(list(rbind(c(16.8, 52.35), c(17.05, 52.35), c(17.05, 52.5), c(16.8, 52.5), c(16.8, 52.35)))), crs = 4326)
}

test_that("GHSL tile and UTM zone are found", {
  expect_equal(pc_ghsl_tiles(poznan_box()), "R3_C20")
  expect_equal(pc_utm_crs(poznan_box())$epsg, 32633L)
  expect_warning(expect_equal(pc_ghs_tiles(poznan_box()), "R3_C20"), "deprecated")
})

test_that("pc_area keeps a projected CRS and refuses degrees", {
  core <- sf::st_buffer(sf::st_transform(poznan_box(), 2180), -3000)
  a <- pc_area(core, poznan_box(), crs = sf::st_crs(core))
  expect_equal(a$crs$epsg, 2180L)
  expect_equal(pc_area(core, poznan_box())$crs$epsg, 32633L)
  expect_error(pc_area(core, poznan_box(), crs = 4326), "projected and in metres")
})

test_that("GHSL epochs are checked before any download", {
  expect_error(pc_ghsl_download(livorno$area, "pop", tempdir(), epoch = 2012), "1975, 1980")
  expect_error(pc_ghsl_download(livorno$region, "pop", tempdir()), "pc_area")
})

test_that("files move between folders even when rename fails", {
  from <- tempfile(); writeLines("x", from)
  to <- file.path(tempfile(), "y.txt"); dir.create(dirname(to))
  # as file.rename() between file systems ("Invalid cross-device link")
  expect_true(ptcompeteR:::pc_move(from, to, rename = function(...) FALSE))
  expect_false(file.exists(from))
  expect_equal(readLines(to), "x")
})

test_that("an interrupted write leaves no cached file", {
  d <- tempfile(); dir.create(d); out <- file.path(d, "step.rds")
  expect_error(ptcompeteR:::pc_write_atomic(out, function(p) { writeLines("half", p); stop("interrupted") }), "interrupted")
  expect_false(file.exists(out))
  expect_length(list.files(d, all.files = TRUE, no.. = TRUE), 0)
  ptcompeteR:::pc_save_rds(1:3, out)
  expect_equal(readRDS(out), 1:3)
})

test_that("the Java version is read or NA", {
  v <- ptcompeteR:::pc_java_version()
  expect_true(is.na(v) || (is.integer(v) && v >= 1))
})

test_that("OSM other_tags are parsed", {
  tags <- c('"shop"=>"bakery","building:levels"=>"3"', NA, '"amenity"=>"school"')
  expect_equal(ptcompeteR:::pc_tag(tags, "shop"), c("bakery", NA, NA))
  expect_equal(ptcompeteR:::pc_tag(tags, "building:levels"), c("3", NA, NA))
})

test_that("GTFS services on a date follow calendar and exceptions", {
  cal <- data.table::data.table(service_id = c("wk", "we"), monday = c("1", "0"), tuesday = c("1", "0"),
                                wednesday = c("1", "0"), thursday = c("1", "0"), friday = c("1", "0"),
                                saturday = c("0", "1"), sunday = c("0", "1"), start_date = "20251101", end_date = "20251231")
  cd <- data.table::data.table(service_id = c("wk", "extra"), date = "20251127", exception_type = c("2", "1"))
  expect_setequal(ptcompeteR:::pc_active_services(cal, cd, as.Date("2025-11-27")), "extra")
  expect_setequal(ptcompeteR:::pc_active_services(cal, NULL, as.Date("2025-11-29")), "we")
})

test_that("cells apply cutoffs and aggregate destinations", {
  area <- pc_area(sf::st_buffer(sf::st_transform(sf::st_centroid(poznan_box()), 32633), 1000),
                  sf::st_transform(poznan_box(), 32633))
  g <- pc_grid(area, 200)
  g$pop <- ifelse(g$in_core, 0, 40); g$jobs <- ifelse(g$in_core, 20, 0)
  cl <- suppressMessages(pc_cells(g, min_pop = 30, min_jobs = 50, dest_aggregate = 2))
  expect_equal(nrow(cl$origins), sum(!g$in_core))
  expect_true(all(cl$destinations$jobs >= 50))
  expect_equal(sum(cl$destinations$jobs) + sum(g$jobs) * (100 - cl$kept$jobs_kept_pct) / 100, sum(g$jobs), tolerance = 1e-6)
})

test_that("typology classes follow the reference rules", {
  crs <- sf::st_crs(32633)
  set.seed(1)
  xy <- expand.grid(x = seq(0, 9000, 1000), y = seq(0, 9000, 1000))
  o <- sf::st_as_sf(xy, coords = c("x", "y"), crs = crs, remove = FALSE)
  o$pop <- 100; o$ratio <- ifelse(o$x >= 6000 & o$y >= 6000, 5, 2) + stats::rnorm(nrow(o), 0, 0.05)
  o$no_pt <- FALSE; o$no_pt[1] <- TRUE; o$ratio[1] <- NA
  st <- sf::st_as_sf(data.frame(x = c(9000, 0, 6000), y = c(9050, 0, 8000), n_departures = c(100, 2, 50), is_rail = FALSE),
                     coords = c("x", "y"), crs = crs)
  t <- pc_typology(o, st, pop_reference = rep(50, 10))
  hh <- t[t$lisa == "High-High", ]
  expect_true(nrow(hh) > 0)
  expect_true(all(hh$x >= 6000 & hh$y >= 6000))
  expect_equal(as.character(t$priority[t$x == 9000 & t$y == 9000]), "Unexplained car dominance")
  expect_equal(as.character(t$priority[1]), "High priority - infrequent service")   # no PT, stop 0 m away
})
