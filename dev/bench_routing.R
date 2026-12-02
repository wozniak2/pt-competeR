# Speed and effect of the faster routing options (reverse car routing, 90-min car limit), on the
# cells of variant A (run dev/poznan_full.R A first). Usage: Rscript dev/bench_routing.R
source("dev/poznan_inputs.R")
A <- file.path(runs, "poznan_A")
cells <- readRDS(file.path(A, "cells.rds")); grid <- readRDS(file.path(A, "grid.rds")); stops <- readRDS(file.path(A, "stops.rds"))
net <- pc_network(file.path(cache, paste0("network_", ptcompeteR:::pc_key(routing_pbf, gtfs))), routing_pbf, gtfs, memory = NULL)
od_old <- pc_route(net, cells, departure, car_direction = "forward", max_car_time = 120)   # routing as in the reference study
O <- cells$origins; D <- cells$destinations; O$id <- as.character(O$id); D$id <- as.character(D$id)
tm <- function(expr) { t0 <- Sys.time(); v <- force(expr); list(v = v, s = as.numeric(difftime(Sys.time(), t0, units = "secs"))) }
car <- function(from, to, mx) as.data.table(r5r::travel_time_matrix(net, from, to, mode = "CAR", departure_datetime = departure,
                                                                    time_window = 1L, max_trip_duration = mx, progress = FALSE))
r1 <- tm(car(O, D, 120)); r2 <- tm(car(O, D, 90)); r3 <- tm(car(D, O, 120)); r4 <- tm(car(D, O, 90))
pt <- tm(as.data.table(r5r::expanded_travel_time_matrix(net, O, D, mode = c("WALK", "TRANSIT"), departure_datetime = departure,
          time_window = 1L, breakdown = TRUE, max_walk_time = 15, max_trip_duration = 90, max_rides = 3, progress = FALSE)))
cat(sprintf("\nseconds: car forward/120 %.1f | forward/90 %.1f | reverse/120 %.1f | reverse/90 %.1f | PT (all origins, one call) %.1f\n",
            r1$s, r2$s, r3$s, r4$s, pt$s))
f <- r1$v[, .(from_id = as.integer(from_id), to_id = as.integer(to_id), fwd = travel_time_p50)]
b <- r4$v[, .(from_id = as.integer(to_id), to_id = as.integer(from_id), rev = travel_time_p50)]
m <- merge(f, b, by = c("from_id", "to_id"), all = TRUE)
cat("pairs forward/120:", nrow(f), " reverse/90:", nrow(b), " lost by the 90-min cap:", sum(is.na(m$rev)), "\n")
cat("reverse - forward (min):\n"); print(summary(m$rev - m$fwd)); cat("share within 1 min:", round(mean(abs(m$rev - m$fwd) <= 1, na.rm = TRUE), 3),
    " correlation:", round(cor(m$rev, m$fwd, use = "complete.obs"), 4), "\n")
# full pipeline with the new routing (package defaults)
t_new <- tm(pc_route(net, cells, departure))
cat(sprintf("pc_route with new defaults: %.1f s (old run: see poznan_A/timing.csv)\n", t_new$s))
run <- function(od) {
  od <- pc_ratio(pc_congestion(od, cells, pc_congestion_poznan()))
  list(od = od, o = pc_typology(pc_origins(od, cells, area), stops, pop_reference = grid$pop[grid$pop >= 1 & !grid$in_core]))
}
old <- run(od_old); new <- run(t_new$v)
mm <- merge(st_drop_geometry(old$o)[, c("id", "ratio", "lisa", "priority")], st_drop_geometry(new$o)[, c("id", "ratio", "lisa", "priority")], by = "id")
cat("\norigin ratio old vs new: r =", round(cor(mm$ratio.x, mm$ratio.y, use = "complete.obs"), 4),
    " max abs diff:", round(max(abs(mm$ratio.x - mm$ratio.y), na.rm = TRUE), 3), "\n")
cat("same LISA class:", round(100 * mean(mm$lisa.x == mm$lisa.y), 1), "%  same priority (typology cells):",
    round(100 * mean(as.character(mm$priority.x) == as.character(mm$priority.y), na.rm = TRUE), 1), "%\n")
print(merge(attr(old$o, "summary"), attr(new$o, "summary"), by = "priority", suffixes = c("_old", "_new")))
print(cbind(old = pc_pair_summary(old$od)[, c("class", "pct_of_pt_pairs")], new = pc_pair_summary(new$od)$pct_of_pt_pairs))
cat("\nnew vs paper:\n"); print(compare_to_paper(new$o, new$od)[c("ratio_r", "hh", "medians", "moran")])
