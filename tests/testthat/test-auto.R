make_feed <- function(dir, start, end, extra = NULL) {
  dir.create(dir, showWarnings = FALSE)
  writeLines(c("service_id,monday,tuesday,wednesday,thursday,friday,saturday,sunday,start_date,end_date",
               sprintf("wk,1,1,1,1,1,0,0,%s,%s", start, end)), file.path(dir, "calendar.txt"))
  writeLines(c("service_id,date,exception_type", extra), file.path(dir, "calendar_dates.txt"))
  writeLines(c("route_id,service_id,trip_id", "r,wk,t1", "r,wk,t2"), file.path(dir, "trips.txt"))
  dir
}

test_that("feed service period includes added calendar dates", {
  f <- make_feed(file.path(tempdir(), "feedA"), "20261201", "20261220", "wk,20261231,1")
  r <- as.Date(ptcompeteR:::pc_gtfs_range(f), origin = "1970-01-01")
  expect_equal(r, as.Date(c("2026-12-01", "2026-12-31")))
})

test_that("routing day is a Tue-Thu inside the common period and avoids removed days", {
  a <- make_feed(file.path(tempdir(), "feedB"), "20261201", "20261231")
  b <- make_feed(file.path(tempdir(), "feedC"), "20261210", "20261231",
                 c("wk,20261215,2"))                                   # no service on Tue 15 Dec
  d <- pc_pick_date(c(a, b), from = as.Date("2026-12-14"), days = 3)
  expect_true(as.POSIXlt(d)$wday %in% 2:4)
  expect_false(d == as.Date("2026-12-15"))
  expect_true(d >= as.Date("2026-12-10"))
})

test_that("dates written as YYYY-MM-DD are understood", {
  f <- file.path(tempdir(), "feedD"); dir.create(f, showWarnings = FALSE)
  writeLines(c("service_id,monday,tuesday,wednesday,thursday,friday,saturday,sunday,start_date,end_date",
               "wk,1,1,1,1,1,0,0,2026-12-01,2026-12-31"), file.path(f, "calendar.txt"))
  writeLines(c("service_id,date,exception_type", "wk,2026-12-24,2"), file.path(f, "calendar_dates.txt"))
  r <- as.Date(ptcompeteR:::pc_gtfs_range(f), origin = "1970-01-01")
  expect_equal(r, as.Date(c("2026-12-01", "2026-12-31")))
  t <- ptcompeteR:::pc_gtfs_read(f, c("calendar", "calendar_dates"))
  expect_setequal(ptcompeteR:::pc_active_services(t$calendar, t$calendar_dates, as.Date("2026-12-23")), "wk")
  expect_length(ptcompeteR:::pc_active_services(t$calendar, t$calendar_dates, as.Date("2026-12-24")), 0)
})

test_that("job estimate scales with core residents", {
  g <- data.frame(pop = c(55, 55, 110), in_core = c(TRUE, TRUE, FALSE))
  expect_equal(pc_estimate_jobs(g, working_age_share = 0.55, jobs_per_resident = 0.7), 140)
})
