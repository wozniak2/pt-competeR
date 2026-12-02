# Side-by-side maps: published typology vs ptcompeteR (paper inputs) vs ptcompeteR (global inputs, defaults)
# Run dev/compare_paper.R and dev/poznan_full.R B first. Usage: Rscript dev/compare_maps.R
source("dev/poznan_inputs.R")
lv <- c("High priority - no nearby stop", "High priority - infrequent service", "Medium priority", "Unexplained car dominance")
cols <- c("#d7191c", "#fdae61", "#1a9641", "#e6c619"); names(cols) <- lv
norm <- function(x) gsub(" — | – ", " - ", as.character(x))
sq <- function(o, lab) {
  o <- st_transform(o, area$crs)
  o <- o[!is.na(o$priority) & o$priority %in% lv, ]
  st_sf(priority = factor(o$priority, levels = lv), panel = lab, geometry = st_buffer(st_geometry(o), 100, endCapStyle = "SQUARE"))
}
# published: High-High cells + origins without PT (populated ones go to the two High classes)
hh <- paper$hh; hh$priority <- norm(hh$priority)
np <- paper$nopt; np$priority <- norm(np$priority)
np <- np[np$priority != "Low priority", ]
np$priority <- ifelse(np$pt_accessibility %in% c("Poor (600m–1km)", "Very poor (> 1km)"), lv[1], lv[2])
pub <- rbind(sq(hh, "Published"), sq(np, "Published"))
cmp <- readRDS(file.path(runs, "paper_cells", "compare.rds"))$origins
glo <- readRDS(file.path(runs, "poznan_B", "origins.rds"))
d <- rbind(pub, sq(cmp, "ptcompeteR, paper's inputs"), sq(glo, "ptcompeteR, global inputs (defaults)"))
d$panel <- factor(d$panel, levels = unique(d$panel))
res_tab <- aggregate(rep(1, nrow(d)), list(panel = d$panel, priority = d$priority), sum)
print(res_tab)
p <- ggplot2::ggplot() +
  ggplot2::geom_sf(data = st_sf(geometry = area$region), fill = "grey96", colour = "grey60", linewidth = 0.3) +
  ggplot2::geom_sf(data = st_sf(geometry = area$core), fill = "grey85", colour = "grey30", linewidth = 0.3) +
  ggplot2::geom_sf(data = d, ggplot2::aes(fill = priority), colour = NA) +
  ggplot2::scale_fill_manual(values = cols, name = NULL, drop = FALSE) +
  ggplot2::facet_wrap(~panel, nrow = 1) +
  ggplot2::theme_void(base_size = 12) +
  ggplot2::theme(legend.position = "bottom", strip.text = ggplot2::element_text(face = "bold", size = 12, margin = ggplot2::margin(b = 6)))
ggplot2::ggsave("man/figures/README-poznan-comparison.png", p, width = 13, height = 5.6, dpi = 150, bg = "white")
cat("saved man/figures/README-poznan-comparison.png\n")
