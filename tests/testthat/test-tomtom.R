# TomTom congestion factors, with the web request replaced by a stand-in (no key, no network)

test_that("TomTom factors are band medians of TomTom / r5r car time", {
  local_mocked_bindings(pc_tomtom_time = function(o, d, depart, key) {
    # 30 km/h door to door, so the factor varies with each pair's r5r time
    km <- sqrt(((o[1] - d[1]) * 111 * cos(o[2] * pi / 180))^2 + ((o[2] - d[2]) * 111)^2)
    km * 1.3 / 30 * 3600
  })
  od <- livorno$od[, c("from_id", "to_id", "car_time", "pt_time")]
  f <- suppressMessages(pc_congestion_tomtom(od, livorno$cells, livorno$departure, key = "test", n = 24))
  p <- attr(f, "pairs")
  expect_equal(nrow(p), 24)
  expect_equal(sum(f$n), 24)
  expect_equal(p$ratio, p$tomtom_time / p$car_time)
  b <- findInterval(p$euclid_km * 1.3, c(f$lower_km, Inf))
  for (i in which(f$n >= 5)) expect_equal(f$k[i], round(stats::median(p$ratio[b == i]), 3))
  for (i in which(f$n < 5)) expect_equal(f$k[i], round(stats::median(p$ratio), 3))
  # usable as factors
  od2 <- pc_congestion(od, livorno$cells, f)
  expect_true(all(od2$car_time_cal > 0, na.rm = TRUE))
})

test_that("TomTom failures stop with a clear message that never shows the key", {
  local_mocked_bindings(pc_tomtom_time = function(o, d, depart, key) "key refused or daily limit reached (HTTP 403)")
  od <- livorno$od[, c("from_id", "to_id", "car_time", "pt_time")]
  e <- tryCatch(suppressMessages(pc_congestion_tomtom(od, livorno$cells, livorno$departure, key = "SECRETKEY123", n = 20)),
                error = function(e) conditionMessage(e))
  expect_match(e, "daily limit")
  expect_false(grepl("SECRETKEY123", e))
  withr::local_options(ptcompeteR.tomtom_key = NULL)
  withr::local_envvar(TOMTOM_API_KEY = "")
  expect_null(pc_tomtom_key())
  expect_error(pc_congestion_tomtom(od, livorno$cells, livorno$departure), "no TomTom API key")
})

test_that("the TomTom key comes from the option first, then the environment", {
  withr::local_envvar(TOMTOM_API_KEY = "from_env")
  withr::local_options(ptcompeteR.tomtom_key = NULL)
  expect_equal(pc_tomtom_key(), "from_env")
  withr::local_options(ptcompeteR.tomtom_key = "from_option")
  expect_equal(pc_tomtom_key(), "from_option")
})

test_that("TomTom is asked about the same weekday and hour in the future", {
  now <- as.POSIXct("2026-12-03 10:00:00")
  d <- ptcompeteR:::pc_tomtom_depart(as.POSIXct("2026-11-17 07:00:00"), now)   # a past Tuesday
  expect_true(d > now + 86400)
  expect_equal(format(d, "%a %H:%M"), "Tue 07:00")
  later <- as.POSIXct("2027-01-12 07:00:00")
  expect_equal(ptcompeteR:::pc_tomtom_depart(later, now), later)
})
