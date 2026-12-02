poznan_box <- function() {
  sf::st_sfc(sf::st_polygon(list(rbind(c(16.8, 52.35), c(17.05, 52.35), c(17.05, 52.5), c(16.8, 52.5), c(16.8, 52.35)))), crs = 4326)
}

test_that("GHSL tile and UTM zone are found", {
  expect_equal(pc_ghs_tiles(poznan_box()), "R3_C20")
  expect_equal(pc_utm_crs(poznan_box())$epsg, 32633L)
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
