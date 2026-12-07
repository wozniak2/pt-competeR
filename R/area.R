#' Define the study area
#'
#' The core city holds the destinations (workplaces); the region is the whole
#' commuting area whose residents are the origins. The core is always added to
#' the region.
#'
#' @param core sf or sfc polygon(s) of the core city.
#' @param region sf or sfc polygon(s) of the commuting region, for example a
#'   GHSL Functional Urban Area or a set of municipalities.
#' @param crs CRS used for the grid and all distances: anything [sf::st_crs()]
#'   accepts (EPSG code, WKT, `crs` object), projected and in metres. Default:
#'   the UTM zone of the region's centre. To keep the CRS of your own boundary
#'   files, pass `crs = sf::st_crs(region)` (for example a national grid such
#'   as EPSG:2180 in Poland). Geographic CRSs (degrees, such as EPSG:4326) are
#'   refused.
#' @param centre Optional point (sf/sfc or `c(lon, lat)`) used as the city
#'   centre for distance-to-centre predictors. Default: centroid of the core.
#' @return An object of class `pc_area`: a list with `core`, `region` (sfc in
#'   `crs`), `centre` (sfc point) and `crs`.
#' @export
#' @examples
#' core <- sf::st_buffer(sf::st_sfc(sf::st_point(c(10.31, 43.55)), crs = 4326), 4000)
#' region <- sf::st_buffer(core, 15000)
#' pc_area(core, region)
#' # another projected CRS instead of UTM, here the European LAEA grid
#' pc_area(core, region, crs = 3035)
pc_area <- function(core, region, crs = NULL, centre = NULL) {
  # project first: planar repair and union avoid s2 failures on imperfect boundary files
  crs <- if (is.null(crs)) pc_utm_crs(region) else sf::st_crs(crs)
  if (is.na(crs)) stop("`crs` is not a valid CRS")
  if (isTRUE(sf::st_is_longlat(crs)) || !identical(crs$units_gdal, "metre")) {
    stop("`crs` must be projected and in metres (", crs$input, " is not); ",
         "leave it NULL for the UTM zone or pass e.g. a national grid")
  }
  g_core <- sf::st_union(sf::st_make_valid(sf::st_transform(sf::st_geometry(core), crs)))
  g_reg <- sf::st_union(sf::st_make_valid(sf::st_transform(sf::st_geometry(region), crs)))
  g_reg <- sf::st_union(g_reg, g_core)
  # unions leave near-duplicate vertices that are invalid on the sphere (s2) once back in degrees
  g_core <- pc_drop_close_vertices(g_core)
  g_reg <- pc_drop_close_vertices(g_reg)
  if (is.null(centre)) {
    centre <- sf::st_centroid(g_core)
  } else if (is.numeric(centre)) {
    centre <- sf::st_transform(sf::st_sfc(sf::st_point(centre), crs = 4326), crs)
  } else {
    centre <- sf::st_transform(sf::st_geometry(centre)[1], crs)
  }
  structure(list(core = g_core, region = g_reg, centre = centre, crs = crs), class = "pc_area")
}

#' @export
print.pc_area <- function(x, ...) {
  a_core <- as.numeric(sf::st_area(x$core)) / 1e6
  a_reg <- as.numeric(sf::st_area(x$region)) / 1e6
  cat(sprintf("<pc_area> core %.0f km2, region %.0f km2, CRS %s\n", a_core, a_reg, x$crs$input))
  invisible(x)
}

#' UTM CRS of the centre of a geometry's bounding box
#' @param x sf or sfc object.
#' @return An `sf::crs` object (WGS 84 / UTM zone).
#' @export
#' @examples
#' pc_utm_crs(livorno$area$region)$input
pc_utm_crs <- function(x) {
  b <- unname(as.numeric(sf::st_bbox(sf::st_transform(sf::st_geometry(x), 4326))))
  lon <- (b[1] + b[3]) / 2; lat <- (b[2] + b[4]) / 2
  zone <- floor((lon + 180) / 6) + 1
  sf::st_crs(if (lat >= 0) 32600 + zone else 32700 + zone)
}

# download to a temporary name and rename only when complete, so an interrupted download never
# leaves a truncated file that later runs would take for a cached one
pc_download <- function(url, dest, timeout = 3600) {
  op <- options(timeout = max(timeout, getOption("timeout"))); on.exit(options(op))
  part <- paste0(dest, ".part")
  unlink(part)
  ok <- tryCatch({ utils::download.file(url, part, mode = "wb", quiet = TRUE) == 0 },
                 error = function(e) FALSE, warning = function(w) FALSE)
  if (ok && file.exists(part) && file.size(part) > 0) return(pc_move(part, dest))
  unlink(part)
  FALSE
}

# move a file, replacing `to`. file.rename() cannot move between file systems (on Linux the
# session's temporary folder is often on another one: "Invalid cross-device link"), so copy then.
pc_move <- function(from, to, rename = file.rename) {
  if (suppressWarnings(rename(from, to))) return(TRUE)
  ok <- file.copy(from, to, overwrite = TRUE) && file.exists(to) && file.size(to) == file.size(from)
  if (ok) unlink(from) else unlink(to)
  ok
}

# Write a cached file through a temporary name in the same folder: an interrupted write never
# leaves a truncated file that later runs would reuse. `write` gets the temporary path.
pc_write_atomic <- function(out, write) {
  part <- file.path(dirname(out), paste0(".part_", basename(out)))   # same extension, for GDAL
  unlink(part)
  on.exit(unlink(part))
  write(part)
  if (!file.exists(part) || !pc_move(part, out)) stop("could not write ", out)
  out
}

# zip the files of a folder (no subfolders) into `out`
pc_zip_dir <- function(src, out) {
  pc_write_atomic(out, function(p) zip::zip(p, files = list.files(src), root = src))
}

# Version of the calculations behind saved steps. Change it only when a change in the code
# changes results (not for documentation or new features), so that a new release does not make
# every user route their cities again.
pc_method_version <- "1"

# Version of the steps after the routing (typology, models): change it when they change, so saved
# results are reclassified (seconds) without routing again.
# 2: cells with no timetable data set apart and left out of the clusters and models
pc_typology_version <- "typology 2"

# content fingerprint of input files: a re-downloaded but identical timetable keeps its key.
# md5 for files up to 1 GB (remembered per path, size and time, so each file is read once per
# session); size and modification time for larger files.
pc_file_ids <- new.env(parent = emptyenv())
pc_file_id <- function(x) {
  fi <- file.info(x)
  vapply(seq_along(x), function(i) {
    if (is.na(fi$size[i]) || fi$size[i] > 1e9) return(paste(fi$size[i], as.numeric(fi$mtime[i])))
    memo <- paste(normalizePath(x[i], winslash = "/"), fi$size[i], as.numeric(fi$mtime[i]))
    if (is.null(pc_file_ids[[memo]])) pc_file_ids[[memo]] <- unname(tools::md5sum(x[i]))
    pc_file_ids[[memo]]
  }, character(1))
}

# short key identifying input files (by content) and/or an area and settings
pc_key <- function(...) {
  parts <- lapply(list(...), function(x) {
    if (inherits(x, "pc_area")) return(paste(c(round(pc_bbox_ll(x), 5),   # extent and size of region and core
                                               round(as.numeric(sf::st_area(x$region)) / 1e4),
                                               round(as.numeric(sf::st_area(x$core)) / 1e4)), collapse = ","))
    if (is.character(x) && length(x) && all(file.exists(x)) && !any(dir.exists(x))) {
      return(paste(basename(x), pc_file_id(x), collapse = ";"))
    }
    if (inherits(x, "POSIXt") || inherits(x, "Date")) return(format(x, "%Y-%m-%d %H:%M:%S"))
    paste(deparse(x, control = c("keepNA", "keepInteger")), collapse = "")
  })
  f <- tempfile(); on.exit(unlink(f))
  writeLines(paste(unlist(parts), collapse = "|"), f)
  substr(unname(tools::md5sum(f)), 1, 8)
}

# bounding box of the region in lon/lat, optionally buffered (metres)
pc_bbox_ll <- function(area, buffer = 0) {
  r <- area$region
  if (buffer > 0) r <- sf::st_buffer(r, buffer)
  unname(as.numeric(sf::st_bbox(sf::st_transform(r, 4326))))
}

# saveRDS() through a temporary file, so an interrupted run never leaves a truncated saved step
pc_save_rds <- function(object, file) {
  invisible(pc_write_atomic(file, function(p) saveRDS(object, p)))
}
