# Robustness table of a batch run (dev/batch_cities.R): one row per city with the data-quality label.
# usage (from the package root): Rscript dev/batch_report.R
runs <- Sys.getenv("PTC_RUNS")
st <- utils::read.csv(file.path(runs, "batch_status.csv"), encoding = "UTF-8")
tag <- function(x) gsub("[^A-Za-z0-9]+", "_", iconv(x, "UTF-8", "ASCII//TRANSLIT"))
rows <- lapply(seq_len(nrow(st)), function(i) {
  f <- file.path(runs, paste0("auto_", tag(st$city[i])), "city_summary.csv")
  s <- if (st$exit[i] == 0 && file.exists(f)) utils::read.csv(f, encoding = "UTF-8") else NULL
  data.frame(city = sub(" *\\(.*\\)", "", st$city[i]), country = st$country[i],
             outcome = if (!is.null(s)) s$data_quality else if (st$exit[i] == 124) "timed out" else if (grepl("GTFS", st$error[i])) "no usable GTFS" else "error",
             pt_coverage = if (!is.null(s)) s$pt_coverage_pct else NA, car_coverage = if (!is.null(s)) s$car_coverage_pct else NA,
             comparable = if (!is.null(s)) s$pct_pairs_comparable else NA,
             high_priority = if (!is.null(s)) s$pct_residents_high_priority else NA, minutes = st$minutes[i])
})
tab <- do.call(rbind, rows)
tab <- tab[order(match(tab$outcome, c("good", "partial", "incomplete", "timed out", "no usable GTFS", "error")), -tab$pt_coverage), ]
print(tab, row.names = FALSE)
print(table(tab$outcome))
utils::write.csv(tab, file.path(runs, "batch_report.csv"), row.names = FALSE)
