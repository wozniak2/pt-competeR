# Example data `livorno`: a complete automatic run for Livorno (Italy), reduced to what the
# examples, the vignette and the website need. Recreate from the package root with
#   Rscript data-raw/livorno.R <cache folder>
# (needs Java 21 for the routing; osmium recommended).
options(java.parameters = "-Xmx8G")
pkgload::load_all(".", quiet = TRUE)
args <- commandArgs(TRUE)
cache <- if (length(args)) args[1] else pc_cache_dir()
res <- pc_run_city("Livorno", country = "Italy", dir = file.path(tempdir(), "livorno"), cache_dir = cache, memory = NULL)
# publisher names instead of cache file names (for attribution)
publisher <- vapply(res$inputs$gtfs, function(z) {
  a <- data.table::fread(text = readLines(unz(z, "agency.txt"), encoding = "UTF-8"), nrows = 1)
  if (grepl("at-bus", a$agency_url)) "Autolinee Toscane" else tools::toTitleCase(tolower(a$agency_name))
}, character(1))
names(publisher) <- basename(res$inputs$gtfs)
res$stops$feed <- unname(publisher[res$stops$feed])
od <- data.table::copy(res$od)
num <- names(od)[vapply(od, is.double, logical(1))]
od[, (num) := lapply(.SD, round, 2), .SDcols = num]
in_region <- lengths(sf::st_intersects(sf::st_transform(res$stops, res$area$crs), sf::st_buffer(res$area$region, 2000))) > 0
livorno <- list(area = res$area, departure = res$departure, cells = res$cells, od = od,
                stops = res$stops[in_region, ], network = res$network, units = res$units,
                feeds = unique(res$stops$feed[in_region]))
attr(livorno$cells$origins, "cell") <- attr(res$origins, "cell")
dir.create("data", showWarnings = FALSE)
save(livorno, file = "data/livorno.rda", compress = "xz")
print(tools::checkRdaFiles("data"))
print(livorno$feeds)
