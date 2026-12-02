# README figure and table: the automatic runs of dev/auto_city.R side by side.
# usage (from the package root): Rscript dev/readme_cities.R Poznan Leipzig Groningen Livorno
suppressMessages({library(ptcompeteR); library(sf)})
runs <- Sys.getenv("PTC_RUNS"); cache <- file.path(runs, "cache")
cities <- commandArgs(TRUE)
maps <- list(); tab <- list()
for (city in cities) {
  dir <- file.path(runs, paste0("auto_", city))
  a <- suppressMessages(pc_find_city(city, cache_dir = cache))
  o <- readRDS(file.path(dir, "origins.rds"))
  tab[[city]] <- utils::read.csv(file.path(dir, "city_summary.csv"))
  maps[[city]] <- pc_map(o, a, title = attr(a, "name"))
}
g <- patchwork::wrap_plots(maps, ncol = 2, guides = "collect") &
  ggplot2::theme(legend.position = "bottom", legend.direction = "horizontal")
ggplot2::ggsave("man/figures/README-cities.png", g, width = 10, height = 10, dpi = 140, bg = "white")
tab <- do.call(rbind, tab)
print(tab)
utils::write.csv(tab, file.path(runs, "cities_summary.csv"), row.names = FALSE)
