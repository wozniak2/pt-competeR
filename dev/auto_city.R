# Fully automatic run for a city given only its name.
# usage (from the package root): Rscript dev/auto_city.R "Leipzig" "Germany"
# Needs PTC_RUNS (output + cache folder); optionally PTCOMPETER_OSMIUM (osmium executable) and JAVA_HOME.
options(java.parameters = "-Xmx20G")
suppressMessages({library(ptcompeteR); library(sf)})
a <- commandArgs(TRUE); city <- a[1]; country <- if (length(a) > 1) a[2] else NULL
runs <- Sys.getenv("PTC_RUNS"); if (!nzchar(runs)) stop("set PTC_RUNS")
dir <- file.path(runs, paste0("auto_", gsub("[^A-Za-z0-9]+", "_", iconv(city, to = "ASCII//TRANSLIT"))))
t0 <- Sys.time()
# Poznan car factors: comparable with the README tables and no TomTom requests (20 cities x 300 would exceed
# the free daily quota); set PTC_TOMTOM=1 to measure each city with your key instead
cong <- if (identical(Sys.getenv("PTC_TOMTOM"), "1")) "auto" else pc_congestion_poznan()
res <- pc_run_city(city, country, dir = dir, cache_dir = file.path(runs, "cache"), memory = NULL, congestion = cong)
cat(sprintf("\n=== %s: total %.1f min (including downloads)\n", city, as.numeric(difftime(Sys.time(), t0, units = "mins"))))
cat("departure:", format(res$inputs$departure), "| jobs in core:", res$inputs$total_jobs, "\n")
cat("GTFS:", basename(res$inputs$gtfs), "\nOSM:", basename(res$inputs$pbf), "\n")
print(utils::read.csv(file.path(dir, "timing.csv")))
print(res$cells$kept)
ps <- pc_pair_summary(res$od); print(ps)
cat("median PT / car:", attr(ps, "median_pt_min"), "/", attr(ps, "median_car_min"), "min\n")
print(attr(res$origins, "summary"))
cat("Moran's I:", round(attr(res$origins, "moran")$estimate[1], 3), "\n")
if (!is.null(res$drivers)) print(res$drivers$impacts[, c("predictor", "total", "p_total")])
cat("\n-- city summary\n"); print(t(res$summary))
if (!is.null(res$units)) {
  cat("\n-- municipalities (highest share of residents in high-priority classes)\n")
  u <- sf::st_drop_geometry(res$units)
  print(utils::head(u[, intersect(c("LAU_NAME", "residents", "mean_ratio", "pct_no_pt", "pct_high_priority"), names(u))], 8), digits = 3)
}
p <- pc_map(res$origins, res$inputs$area) + ggplot2::ggtitle(city)
ggplot2::ggsave(file.path(dir, "typology_map.png"), p, width = 7, height = 7.5, dpi = 150, bg = "white")
