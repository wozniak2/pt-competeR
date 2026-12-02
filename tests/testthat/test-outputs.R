# A tiny synthetic city: 3 origins, 2 destinations, 6 pairs
toy <- function() {
  crs <- sf::st_crs(32633)
  o <- sf::st_as_sf(data.frame(id = 1:3, pop = c(100, 50, 20), x = c(0, 1000, 2000), y = 0), coords = c("x", "y"),
                    crs = crs, remove = FALSE)
  d <- sf::st_as_sf(data.frame(id = 11:12, jobs = c(300, 100), x = c(5000, 6000), y = 0), coords = c("x", "y"),
                    crs = crs, remove = FALSE)
  cells <- list(origins = sf::st_transform(o, 4326), destinations = sf::st_transform(d, 4326))
  od <- data.table::data.table(from_id = rep(1:3, each = 2), to_id = rep(11:12, 3),
                               car_time = c(10, 12, 9, 11, 8, 10), pt_time = c(20, NA, 13, 40, NA, NA))
  od <- pc_ratio(pc_congestion(od, cells, factors = NULL))
  area <- pc_area(sf::st_buffer(sf::st_sfc(sf::st_point(c(5500, 0)), crs = crs), 1500),
                  sf::st_buffer(sf::st_sfc(sf::st_point(c(3000, 0)), crs = crs), 5000), crs = crs)
  list(od = od, cells = cells, area = area)
}

test_that("job accessibility counts jobs within the thresholds", {
  t <- toy()
  a <- pc_accessibility(t$od, t$cells, thresholds = c(15, 30))
  expect_equal(a[id == 1]$jobs_pt_30, 300)        # PT 20 min to the 300-job destination
  expect_equal(a[id == 1]$jobs_car_15, 400)       # car reaches both within 15 min
  expect_equal(a[id == 2]$jobs_pt_15, 300)
  expect_equal(a[id == 3]$jobs_pt_30, 0)
  expect_equal(a[id == 1]$acc_ratio_30, 0.75)
})

test_that("ratios and the workplace view are consistent", {
  t <- toy()
  expect_equal(t$od[from_id == 1 & to_id == 11]$ratio, 2)
  expect_equal(sum(t$od$ratio_class == "No PT itinerary"), 3)
  d <- pc_destinations(t$od, t$cells, t$area)
  expect_equal(d$residents_car[d$id == 11], 170)
  expect_equal(d$residents_pt[d$id == 11], 150)
  expect_equal(d$pct_residents_comparable[d$id == 11], 100 * 50 / 170)   # only origin 2 (13 / 9 min = 1.44)
})

test_that("origins, unit summary and city summary run on a toy city", {
  t <- toy()
  o <- pc_origins(t$od, t$cells, t$area)
  expect_equal(sum(o$no_pt), 1)
  expect_equal(o$ratio[o$id == 1], 2)
  o$priority <- factor(c("High priority - no nearby stop", NA, "High priority - infrequent service"), levels = names(pc_palette()))
  attr(o, "moran") <- list(estimate = 0.5)
  units <- sf::st_sf(LAU_NAME = c("West", "East"), geometry = sf::st_sfc(
    sf::st_polygon(list(rbind(c(-500, -500), c(1500, -500), c(1500, 500), c(-500, 500), c(-500, -500)))),
    sf::st_polygon(list(rbind(c(1500, -500), c(2500, -500), c(2500, 500), c(1500, 500), c(1500, -500)))), crs = 32633))
  u <- pc_unit_summary(o, units)
  expect_equal(u$residents[u$LAU_NAME == "West"], 150)
  expect_equal(u$pct_high_priority[u$LAU_NAME == "East"], 100)
  s <- pc_city_summary(list(area = t$area, od = t$od, origins = o, cells = list(kept = data.frame(origins = 3, destinations = 2,
                            pairs = 6, pop_kept_pct = 100))), name = "Toy")
  expect_equal(s$city, "Toy")
  expect_equal(s$pct_residents_no_pt, round(100 * 20 / 170, 1))
})

test_that("charts and map build", {
  skip_if_not_installed("ggplot2")
  t <- toy()
  expect_s3_class(pc_plot_distance(rbind(t$od, t$od[rep(1, 200)]), bin_km = 10), "ggplot")
  cmp <- data.frame(city = c("A", "B"), pct_pairs_comparable = c(2, 4), pct_residents_high_priority = c(10, 5),
                    pct_residents_no_pt = c(20, 10), jobs_pt_vs_car_60min = c(0.2, 0.4))
  expect_s3_class(pc_plot_cities(cmp), "ggplot")
  o <- pc_origins(t$od, t$cells, t$area)
  o$priority <- factor(c(names(pc_palette())[1], NA, NA), levels = names(pc_palette()))
  expect_s3_class(pc_map(o, t$area), "ggplot")
})

test_that("origins without a car connection are set aside, not counted as 'no PT'", {
  t <- toy()
  od <- t$od[from_id != 3]                       # origin 3 has no car connection at all
  o <- suppressMessages(pc_origins(od, t$cells, t$area))
  expect_false(3 %in% o$id)
  expect_equal(attr(o, "no_car")$from_id, 3L)
  expect_equal(sum(o$no_pt), 0)
})

test_that("too many origins are merged into coarser blocks", {
  area <- pc_area(sf::st_buffer(sf::st_sfc(sf::st_point(c(0, 0)), crs = 32633), 500),
                  sf::st_buffer(sf::st_sfc(sf::st_point(c(0, 0)), crs = 32633), 6000), crs = 32633)
  g <- pc_grid(area, 200); g$pop <- ifelse(g$in_core, 0, 50); g$jobs <- ifelse(g$in_core, 100, 0)
  cl <- suppressMessages(pc_cells(g, max_origins = 400))
  expect_lte(nrow(cl$origins), 400)
  expect_gt(attr(cl$origins, "cell"), 200)
  expect_equal(sum(cl$origins$pop), sum(g$pop[!g$in_core]), tolerance = 1e-6)
})

test_that("keys change with settings and inputs", {
  expect_false(ptcompeteR:::pc_key(list(min_pop = 10)) == ptcompeteR:::pc_key(list(min_pop = 30)))
  expect_equal(ptcompeteR:::pc_key("a", 1), ptcompeteR:::pc_key("a", 1))
  expect_false(ptcompeteR:::pc_key(as.POSIXct("2026-12-01 07:00", tz = "UTC")) ==
                 ptcompeteR:::pc_key(as.POSIXct("2026-12-02 07:00", tz = "UTC")))
})

test_that("Geofabrik cover picks state extracts on a border (offline index)", {
  skip_if_not_installed("osmextract")
  leipzig_fua <- sf::st_sf(geometry = sf::st_sfc(sf::st_polygon(list(rbind(
    c(11.95, 51.2), c(12.75, 51.2), c(12.75, 51.6), c(11.95, 51.6), c(11.95, 51.2)))), crs = 4326))
  p <- ptcompeteR:::pc_geofabrik_cover(leipzig_fua)
  expect_setequal(p$id, c("sachsen", "sachsen-anhalt"))
})
