source("dev/poznan_inputs.R")
grid <- pc_workplaces(pc_population(pc_grid(area, 200), pc_ghsl_download(area, "pop", file.path(cache, "ghs"))),
                      pc_osm_layers(osm_pbf, area, file.path(cache, "osm")), total_jobs, pc_ghsl_download(area, "nres", file.path(cache, "ghs")))
for (mp in c(5, 10, 20, 30)) suppressMessages({ cl <- pc_cells(grid, min_pop = mp, min_jobs = 50); cat("min_pop", mp, ":", cl$kept$origins, "origins,", round(cl$kept$pop_kept_pct, 1), "% residents\n") })
cells <- suppressMessages(pc_cells(grid))
set.seed(7); o <- cells$origins[sample(nrow(cells$origins), 20), ]; o$id <- as.character(o$id)
d <- cells$destinations; d$id <- as.character(d$id)
net <- pc_network(file.path(cache, paste0("network_", ptcompeteR:::pc_key(routing_pbf, gtfs))), routing_pbf, gtfs, memory = NULL)
a <- as.data.table(r5r::travel_time_matrix(net, o, d, mode = c("WALK", "TRANSIT"), departure_datetime = departure, time_window = 1L,
                   max_walk_time = 15, max_trip_duration = 90, max_rides = 3, progress = FALSE))
b <- as.data.table(r5r::expanded_travel_time_matrix(net, o, d, mode = c("WALK", "TRANSIT"), departure_datetime = departure, time_window = 1L,
                   breakdown = TRUE, max_walk_time = 15, max_trip_duration = 90, max_rides = 3, progress = FALSE))
cat("expanded columns:", names(b), "\n"); print(head(b, 5))
cat("rows per pair in expanded:", round(nrow(b) / uniqueN(b[, .(from_id, to_id)]), 2), "\n")
bb <- b[, .(tmin = min(total_time), tmed = median(total_time), n = .N), by = .(from_id, to_id)]
m <- merge(a, bb, by = c("from_id", "to_id"))
cat("pairs ttm:", nrow(a), " expanded:", nrow(bb), " both:", nrow(m), "\n")
print(summary(m$travel_time_p50 - m$tmin)); print(summary(m$travel_time_p50 - m$tmed))
cat("median ttm", median(a$travel_time_p50), " median expanded min", median(bb$tmin), "\n")
b2 <- as.data.table(r5r::expanded_travel_time_matrix(net, o, d, mode = c("WALK", "TRANSIT"), departure_datetime = departure, time_window = 1L,
                   breakdown = FALSE, max_walk_time = 15, max_trip_duration = 90, max_rides = 3, progress = FALSE))
cat("expanded without breakdown, columns:", names(b2), "\n"); print(head(b2, 3))
