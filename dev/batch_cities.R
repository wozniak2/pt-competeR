# Robustness batch: run pc_run_city() on a random sample of mid-size European cities.
# Each city runs in its own R process (dev/auto_city.R) with a time limit; the status of every city is
# collected in batch_status.csv. Usage (from the package root):
#   Rscript dev/batch_cities.R <n> <seed>
# Needs PTC_RUNS (output + cache folder); optionally PTCOMPETER_OSMIUM, JAVA_HOME.
suppressMessages(library(sf)); invisible(suppressMessages(sf_use_s2(FALSE)))
a <- commandArgs(TRUE); n <- if (length(a)) as.integer(a[1]) else 20; seed <- if (length(a) > 1) as.integer(a[2]) else 2026
runs <- Sys.getenv("PTC_RUNS"); cache <- file.path(runs, "cache")
ptcompeteR:::pc_find_city_eurostat("Poznan", NULL, cache)        # makes sure the Eurostat files are cached
d <- file.path(cache, "eurostat")
cty <- st_read(file.path(d, "URAU_RG_100K_2021_4326_CITIES.gpkg"), quiet = TRUE)
cty <- cty[cty$URAU_CATG == "C", ]
lau_f <- file.path(d, "LAU_RG_01M_2021_4326.gpkg")
if (!file.exists(lau_f)) utils::download.file("https://gisco-services.ec.europa.eu/distribution/v2/lau/gpkg/LAU_RG_01M_2021_4326.gpkg",
                                              lau_f, mode = "wb", quiet = TRUE)
lau <- st_read(lau_f, quiet = TRUE)
idx <- vapply(st_intersects(suppressWarnings(st_point_on_surface(lau[, "POP_2021"])), cty),
              function(v) if (length(v)) v[1] else NA_integer_, integer(1))
pop <- tapply(lau$POP_2021[!is.na(idx)], idx[!is.na(idx)], sum, na.rm = TRUE)
cty$pop <- NA; cty$pop[as.integer(names(pop))] <- pop
mid <- st_drop_geometry(cty[!is.na(cty$pop) & cty$pop >= 150000 & cty$pop <= 500000 &
                              !cty$URAU_NAME %in% c("Poznań", "Leipzig", "Groningen", "Livorno"), ])
set.seed(seed)
pick <- mid[sample(nrow(mid), n), c("URAU_CODE", "URAU_NAME", "SHRT_ENGL", "pop")]
cat("cities:\n"); print(pick, row.names = FALSE)
rscript <- file.path(R.home("bin"), "Rscript")
status <- list()
for (i in seq_len(nrow(pick))) {
  city <- pick$URAU_NAME[i]; country <- pick$SHRT_ENGL[i]
  tag <- gsub("[^A-Za-z0-9]+", "_", iconv(city, "UTF-8", "ASCII//TRANSLIT"))
  log <- file.path(runs, paste0("log_batch_", tag, ".txt"))
  unlink(file.path(runs, paste0("auto_", tag), "city_summary.csv"))   # a failed run must not report the last one
  t0 <- Sys.time()
  code <- system2(rscript, c("dev/auto_city.R", shQuote(city), shQuote(country)), stdout = log, stderr = log, timeout = 45 * 60)
  mins <- round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1)
  txt <- readLines(log, warn = FALSE)
  err <- grep("^Error|Execution halted|timed out", txt, value = TRUE)
  msg <- if (length(err)) paste(utils::head(grep("^Error", txt, value = TRUE, perl = TRUE), 1), collapse = " ") else ""
  if (!nzchar(msg) && length(err)) msg <- txt[max(1, which(grepl("Execution halted", txt))[1] - 3)]
  status[[i]] <- data.frame(city = city, country = country, residents = pick$pop[i], exit = code, minutes = mins,
                            ok = file.exists(file.path(runs, paste0("auto_", tag), "city_summary.csv")), error = substr(msg, 1, 200))
  cat(sprintf("[%2d/%d] %-22s %-12s exit %s, %5.1f min %s\n", i, nrow(pick), city, country, code, mins, substr(msg, 1, 120)))
  utils::write.csv(do.call(rbind, status), file.path(runs, "batch_status.csv"), row.names = FALSE)
}
