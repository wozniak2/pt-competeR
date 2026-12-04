test_that("stops mapped in OSM but served by no timetable mark cells as missing data", {
  o0 <- pc_origins(livorno$od, livorno$cells, livorno$area)
  # take the stops away around the populated cells in the typology, so that some have no stop within 600 m
  b0 <- suppressWarnings(pc_typology(o0, livorno$stops))
  hot <- b0[!is.na(b0$priority) & b0$priority != "Low priority", ]
  st <- livorno$stops[lengths(sf::st_is_within_distance(sf::st_transform(livorno$stops, sf::st_crs(hot)), hot, 900)) == 0, ]
  base <- suppressWarnings(pc_typology(o0, st))
  far <- which(base$priority %in% "High priority - no nearby stop")
  expect_gt(length(far), 1)
  crs <- sf::st_crs(base)
  # an OSM stop 100 m from the first such cell, plus a stop that is in the timetables
  p <- sf::st_coordinates(base[far[1], ])
  gap <- sf::st_sfc(sf::st_point(p[1, ] + c(100, 0)), crs = crs)
  known <- sf::st_geometry(sf::st_transform(st[1, ], crs))
  osm <- sf::st_sf(type = c("bus", "bus"), geometry = c(gap, known))
  o <- suppressWarnings(pc_typology(o0, st, osm_stops = osm))
  expect_equal(as.character(o$priority[far[1]]), "No timetable data")
  # every cell in the gap is set apart, and only those
  expect_identical(o$timetable_gap, o$dist_to_stop_m >= 600 & o$dist_to_untimetabled_stop_m < 600)
  expect_true(all(o$priority[o$timetable_gap] == "No timetable data"))
  expect_true(all(o$lisa[o$timetable_gap] == "No timetable data"))
  expect_false(any(o$priority[!o$timetable_gap] %in% "No timetable data"))
  expect_false(any(base$timetable_gap))
  # and left out of the models
  expect_message(use <- pc_model_rows(o), "no timetable data left out")
  expect_identical(use, !o$no_pt & !o$timetable_gap)
  expect_identical(suppressMessages(pc_model_rows(base)), !base$no_pt)
  # the timetabled stop changes nothing on its own
  o2 <- suppressWarnings(pc_typology(o0, st, osm_stops = osm[2, ]))
  expect_identical(as.character(o2$priority), as.character(base$priority))
  # summaries: not counted as high priority, reported on their own
  run <- list(area = livorno$area, departure = livorno$departure, od = livorno$od, origins = o, cells = livorno$cells)
  s <- pc_city_summary(run)
  s0 <- pc_city_summary(utils::modifyList(run, list(origins = base)))
  expect_lt(s$pct_residents_high_priority, s0$pct_residents_high_priority)
  expect_gt(s$pct_residents_no_timetable_data, 0)
  expect_gt(pc_coverage(o, st, livorno$cells)$no_timetable_pct, 0)
  expect_true(is.na(pc_coverage(base, st, livorno$cells)$no_timetable_pct))
  # input data that would be good are only partial when 10% or more of residents have no timetable data
  full <- suppressWarnings(pc_typology(o0, livorno$stops, osm_stops = osm[2, ]))
  expect_equal(pc_coverage(full, livorno$stops, livorno$cells)$quality, "good")
  full$dist_to_stop_m <- 700; full$dist_to_untimetabled_stop_m <- 100
  cv <- pc_coverage(full, livorno$stops, livorno$cells)
  expect_gte(cv$no_timetable_pct, 10)
  expect_equal(cv$quality, "partial")
  u <- pc_unit_summary(o, sf::st_sf(name = "all", geometry = sf::st_geometry(livorno$area$region)))
  expect_true("pct_no_timetable_data" %in% names(u))
  if (requireNamespace("ggplot2", quietly = TRUE)) {
    expect_match(pc_map(o, livorno$area)$labels$subtitle, "no timetable data")
    expect_false(grepl("timetable", pc_map(base, livorno$area)$labels$subtitle))
  }
})
