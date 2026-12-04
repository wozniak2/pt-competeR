# Full Poznan run on global inputs (GHS-POP, OSM workplaces) and comparison with the paper.
# usage (from the package root): Rscript dev/poznan_full.R A|B|C
#   A: fastest (origins >= 30 residents, destinations = 400 m blocks >= 50 jobs)
#   B: package defaults (origins >= 10 residents, destinations = 400 m blocks >= 50 jobs)
#   C: paper settings (origins >= 10 residents, destinations = 200 m cells >= 30 jobs)
source("dev/poznan_inputs.R")
v <- commandArgs(TRUE)[1]; if (is.na(v)) v <- "A"
ca <- switch(v, A = list(min_pop = 30), B = list(), C = list(min_pop = 10, min_jobs = 30, dest_aggregate = 1))
dir <- file.path(runs, paste0("poznan_", v))
t0 <- Sys.time()
res <- pc_run(area, dir, pbf = routing_pbf, gtfs = gtfs, departure = departure, total_jobs = total_jobs,
              osm_pbf = osm_pbf, congestion = pc_congestion_poznan(), cells_args = ca, memory = NULL,
              cache_dir = cache)
cat(sprintf("\n=== variant %s: total %.1f min\n", v, as.numeric(difftime(Sys.time(), t0, units = "mins"))))
print(utils::read.csv(file.path(dir, "timing.csv")))
print(res$cells$kept)
cmp <- compare_to_paper(res$origins, res$od)
print(cmp)
if (!is.null(res$drivers)) { print(res$drivers$comparison); print(res$drivers$impacts) }
saveRDS(cmp, file.path(dir, "comparison.rds"))
# classified as the paper does, without the check against OpenStreetMap stops (the README table)
o_paper <- suppressWarnings(pc_typology(pc_origins(res$od, res$cells, area),
                                        res$stops, pop_reference = res$grid$pop[res$grid$pop >= 1 & !res$grid$in_core]))
cmp_paper_method <- compare_to_paper(o_paper, res$od)
print(cmp_paper_method$classes)
saveRDS(cmp_paper_method, file.path(dir, "comparison_paper_method.rds"))
