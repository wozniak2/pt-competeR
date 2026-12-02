# README figure: typology map of the Poznan default run (run dev/poznan_full.R A first)
source("dev/poznan_inputs.R")
o <- readRDS(file.path(runs, "poznan_A", "origins.rds"))
p <- pc_map(o, area) + ggplot2::theme(legend.position = "bottom", legend.direction = "vertical",
                                      legend.title = ggplot2::element_text(face = "bold"))
dir.create("man/figures", showWarnings = FALSE, recursive = TRUE)
ggplot2::ggsave("man/figures/README-poznan-typology.png", p, width = 6.5, height = 7.5, dpi = 150, bg = "white")
