# Decompose the differences between ptcompeteR and the published Poznan analysis.
# The package method is run on the paper's own cells, residents and jobs, so the remaining
# differences come from the method (PT times, car times, calibration), not the inputs.
# Needs, besides the variables in dev/poznan_inputs.R:
#   PTC_PAPER_ITIN  the paper's itineraries_weights.csv (one row per OD pair with a PT itinerary)
# usage (from the package root): Rscript dev/compare_paper.R
source("dev/poznan_inputs.R")
out <- file.path(runs, "paper_cells"); dir.create(out, showWarnings = FALSE)
crs <- area$crs

# ---- the paper's cells as a pc_cells() object --------------------------------------------------
pc <- function(f, w, wn) {
  g <- st_read(file.path(repo, "revision/run", f), quiet = TRUE)
  xy <- st_coordinates(st_transform(g, crs))
  d <- data.frame(id = g$id, v = g[[w]], x = xy[, 1], y = xy[, 2]); names(d)[2] <- wn
  st_transform(st_as_sf(d, coords = c("x", "y"), crs = crs, remove = FALSE), 4326)
}
cells <- list(origins = pc("origins_10_cutoff.gpkg", "working_age_pop", "pop"),
              destinations = pc("destinations_30_cutoff.gpkg", "workplaces", "jobs"))
cat("paper cells:", nrow(cells$origins), "origins,", nrow(cells$destinations), "destinations\n")

# ---- package routing on these cells --------------------------------------------------------------
net <- pc_network(file.path(cache, paste0("network_", ptcompeteR:::pc_key(routing_pbf, gtfs))), routing_pbf, gtfs, memory = NULL)
t0 <- Sys.time()
od <- pc_route(net, cells, departure, out_dir = file.path(out, "od_chunks"))
cat(sprintf("package routing: %.1f min\n", as.numeric(difftime(Sys.time(), t0, units = "mins"))))
od <- pc_ratio(pc_congestion(od, cells, pc_congestion_poznan()))

# ---- the paper's pair times (as in revision scripts 10/20) ---------------------------------------
it <- fread(env("PTC_PAPER_ITIN"), select = c("from_id", "to_id", "departure_time", "total_duration_pt", "total_distance_car"))
cat("paper itinerary rows:", nrow(it), " unique pairs:", nrow(unique(it[, .(from_id, to_id)])), "\n")
it <- it[it[, .I[which.min(total_duration_pt)], by = .(from_id, to_id)]$V1]
tt <- as.data.table(read.csv(gzfile(file.path(rev, "calibration/ttm_routed.csv.gz"))))
tt[, `:=`(from_id = as.integer(from_id), to_id = as.integer(to_id))]
kb <- fread(file.path(rev, "outputs/ttm_calibration_by_band.csv"))
it <- merge(it, tt[, .(from_id, to_id, ttm_min)], by = c("from_id", "to_id"))
it[, band := cut(total_distance_car / 1000, c(0, 5, 10, 15, 20, 30, Inf), labels = kb$band, right = FALSE)]
it[, `:=`(paper_car = ttm_min * kb$k_total[match(band, kb$band)], paper_pt = total_duration_pt)]
it[, dep_offset := as.numeric(difftime(as.POSIXct(paste("2025-11-27", departure_time)), as.POSIXct("2025-11-27 07:00:00"), units = "mins"))]

# ---- pair-level decomposition ---------------------------------------------------------------------
m <- merge(od[, .(from_id, to_id, pkg_pt = pt_time, pkg_car_ff = car_time, pkg_car = car_time_cal)],
           it[, .(from_id, to_id, paper_pt, paper_car, ttm_min, dep_offset)], by = c("from_id", "to_id"), all = TRUE)
both <- m[!is.na(pkg_pt) & !is.na(paper_pt) & !is.na(pkg_car) & !is.na(paper_car)]
cat("\n== PAIR COVERAGE\n")
cat("pairs with a PT itinerary: paper", sum(!is.na(m$paper_pt)), "| package", sum(!is.na(m$pkg_pt)), "| both", nrow(both),
    "| only paper", sum(!is.na(m$paper_pt) & is.na(m$pkg_pt)), "| only package", sum(is.na(m$paper_pt) & !is.na(m$pkg_pt)), "\n")
s <- function(a, b) sprintf("r %.3f | median diff %+.1f min | MAE %.1f", cor(a, b), median(a - b), mean(abs(a - b)))
cat("\n== PAIR TIMES (package - paper), pairs in both\n")
cat("PT time                         ", s(both$pkg_pt, both$paper_pt), "\n")
cat("PT time vs paper + wait at home ", s(both$pkg_pt, both$paper_pt + both$dep_offset), "\n")
cat("  paper departure after 07:00: median", median(both$dep_offset), "min, mean", round(mean(both$dep_offset), 1), "\n")
cat("car free-flow (pkg reverse vs paper forward TTM)", s(both$pkg_car_ff, both$ttm_min), "\n")
cat("car calibrated                  ", s(both$pkg_car, both$paper_car), "\n")
both[, pkg_car := pmax(pkg_car, 1)]
both[, `:=`(r_paper = paper_pt / paper_car, r_pkg = pkg_pt / pkg_car,
            r_pkgPT_paperCar = pkg_pt / paper_car, r_paperPT_pkgCar = paper_pt / pkg_car,
            r_paperPTwait = (paper_pt + dep_offset) / paper_car)]
cat("\n== PAIR RATIO, correlation with the paper's ratio\n")
for (v in c("r_pkg", "r_pkgPT_paperCar", "r_paperPT_pkgCar", "r_paperPTwait"))
  cat(sprintf("%-18s r %.3f | median %.2f (paper %.2f)\n", v, cor(both[[v]], both$r_paper), median(both[[v]]), median(both$r_paper)))
cls <- function(r) cut(r, c(0, 1, 1.5, 2, Inf), labels = c("PT faster", "Comparable", "Moderate", "Severe"), right = TRUE)
cat("\nratio classes on common pairs (% of pairs):\n")
print(round(100 * rbind(paper = prop.table(table(cls(both$r_paper))), package = prop.table(table(cls(both$r_pkg))),
                        paper_with_wait = prop.table(table(cls(both$r_paperPTwait)))), 2))

# ---- origin level -----------------------------------------------------------------------------------
J <- data.table(to_id = as.integer(cells$destinations$id), jobs = cells$destinations$jobs)
b2 <- merge(both, J, by = "to_id")
org <- b2[, lapply(.SD, function(v) sum(v * jobs) / sum(jobs)), by = from_id,
          .SDcols = c("r_paper", "r_pkg", "r_pkgPT_paperCar", "r_paperPT_pkgCar", "r_paperPTwait")]
reg <- paper$reg[, .(from_id, tt_ratio)]
org <- merge(org, reg, by = "from_id")
cat("\n== ORIGIN RATIO (job-weighted over common pairs), n =", nrow(org), "\n")
cat("paper recomputed vs published tt_ratio: r", round(cor(org$r_paper, org$tt_ratio), 4), "\n")
for (v in c("r_pkg", "r_pkgPT_paperCar", "r_paperPT_pkgCar", "r_paperPTwait"))
  cat(sprintf("%-18s vs published: Pearson %.3f, Spearman %.3f\n", v, cor(org[[v]], org$tt_ratio), cor(org[[v]], org$tt_ratio, method = "spearman")))

# ---- full package pipeline on the paper's cells: origins, typology ---------------------------------
stops <- pc_stops(gtfs, as.Date(departure), area)
popg <- st_read(file.path(repo, "GIS/pop_grid.gpkg"), quiet = TRUE)
o <- pc_typology(pc_origins(od, cells, area), stops, pop_reference = popg$working_age_pop)
saveRDS(list(od = od, origins = o, both = both, org = org), file.path(out, "compare.rds"))
cmp <- compare_to_paper(o, od)
cat("\n== PACKAGE METHOD ON PAPER CELLS vs PAPER\n"); print(cmp)
cat("population threshold: package", attr(o, "pop_threshold"), "\n")
