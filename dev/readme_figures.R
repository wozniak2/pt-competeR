# README figures from the automatic runs: Poznan map, ratio by distance, city comparison, 4-city maps.
# usage (from the package root): Rscript dev/readme_figures.R Poznan Leipzig Groningen Livorno
options(java.parameters = "-Xmx16G")
suppressMessages({library(ptcompeteR); library(sf)})
runs <- Sys.getenv("PTC_RUNS"); cache <- file.path(runs, "cache")
cities <- commandArgs(TRUE); if (!length(cities)) cities <- c("Poznan", "Leipzig", "Groningen", "Livorno")
res <- list()
for (city in cities) {
  t0 <- Sys.time()
  res[[city]] <- suppressMessages(pc_run_city(city, dir = file.path(runs, paste0("auto_", city)), cache_dir = cache, memory = NULL))
  cat(sprintf("%s: %.1f s\n", city, as.numeric(difftime(Sys.time(), t0, units = "secs"))))
}
print(res[[1]])
dir.create("man/figures", showWarnings = FALSE)
r1 <- res[[1]]
ggplot2::ggsave("man/figures/README-map.png", pc_map(r1$origins, r1$area, title = attr(r1$area, "name")),
                width = 7, height = 7.6, dpi = 150)
ggplot2::ggsave("man/figures/README-distance.png", pc_plot_distance(r1, title = paste("PT competitiveness by trip length,", attr(r1$area, "name"))),
                width = 7.5, height = 4.2, dpi = 150)
cmp <- pc_compare_cities(lapply(res, identity)); print(cmp)
ggplot2::ggsave("man/figures/README-compare.png", pc_plot_cities(cmp), width = 9, height = 4.6, dpi = 150)
surface <- "#fcfcfb"
g <- patchwork::wrap_plots(lapply(res, function(r) pc_map(r$origins, r$area, title = attr(r$area, "name"))), ncol = 2, guides = "collect") +
  patchwork::plot_annotation(theme = ggplot2::theme(plot.background = ggplot2::element_rect(fill = surface, colour = NA))) &
  ggplot2::theme(legend.position = "bottom")
ggplot2::ggsave("man/figures/README-cities.png", g, width = 10, height = 11, dpi = 140, bg = surface)
utils::write.csv(cmp, file.path(runs, "cities_summary.csv"), row.names = FALSE)
