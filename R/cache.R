#' Where ptcompeteR keeps downloads and results
#'
#' Downloads (boundaries, OpenStreetMap extracts, timetables, GHSL rasters) and
#' routing networks are kept in one cache shared by all cities, so a second
#' city in the same country, or a repeat run, needs no new downloads. Results
#' of [pc_run_city()] go to a folder per city. Both default to the standard
#' user folders of [tools::R_user_dir()]; set the options
#' `ptcompeteR.cache_dir` and `ptcompeteR.runs_dir` (for example in
#' `.Rprofile`) or pass `cache_dir` and `dir` to use other folders.
#'
#' @return A path.
#' @seealso [pc_cache_info()] and [pc_cache_clear()] to see and free the space
#'   the cache takes.
#' @export
#' @examples
#' pc_cache_dir()
#' pc_runs_dir()
pc_cache_dir <- function() {
  getOption("ptcompeteR.cache_dir", tools::R_user_dir("ptcompeteR", "cache"))
}

#' @rdname pc_cache_dir
#' @export
pc_runs_dir <- function() {
  getOption("ptcompeteR.runs_dir", file.path(tools::R_user_dir("ptcompeteR", "data"), "runs"))
}

# parts of the cache: folder pattern, description, and what deleting them costs
pc_cache_parts <- function() {
  data.frame(
    part = c("networks", "osm", "gtfs", "ghs", "eurostat"),
    pattern = c("^network_", "^osm$", "^gtfs$", "^ghs$", "^eurostat$"),
    content = c("routing networks, one per study area", "OpenStreetMap extracts (Geofabrik) and their clips",
                "timetables (GTFS) and their clips", "GHSL population and building rasters",
                "Eurostat city, FUA and municipal boundaries"),
    if_deleted = c("rebuilt in about a minute on the next run of that city",
                   "downloaded again (100 MB to a few GB per country)", "downloaded again (minutes per country)",
                   "downloaded again (tiles of about 100 MB)", "downloaded again (about 90 MB)"),
    stringsAsFactors = FALSE)
}

pc_dir_size <- function(paths) {
  vapply(paths, function(p) {
    f <- if (dir.exists(p)) list.files(p, recursive = TRUE, full.names = TRUE, all.files = TRUE) else p
    sum(file.size(f), na.rm = TRUE)
  }, numeric(1), USE.NAMES = FALSE)
}

#' Size of the download cache
#'
#' @param cache_dir Cache folder (default [pc_cache_dir()]).
#' @return A data frame with one row per part of the cache: `part`, `content`,
#'   `size_mb` and what deleting it costs (`if_deleted`), printed with the
#'   total and the folder.
#' @seealso [pc_cache_clear()]
#' @export
#' @examples
#' pc_cache_info(tempdir())
pc_cache_info <- function(cache_dir = pc_cache_dir()) {
  parts <- pc_cache_parts()
  top <- if (dir.exists(cache_dir)) list.files(cache_dir, full.names = TRUE) else character(0)
  parts$size_mb <- vapply(parts$pattern, function(p) {
    round(sum(pc_dir_size(top[grepl(p, basename(top))])) / 1e6, 1)
  }, numeric(1), USE.NAMES = FALSE)
  out <- parts[, c("part", "content", "size_mb", "if_deleted")]
  attr(out, "cache_dir") <- cache_dir
  class(out) <- c("pc_cache_info", "data.frame")
  out
}

#' @export
print.pc_cache_info <- function(x, ...) {
  cat(sprintf("ptcompeteR cache: %s\n%s MB in all\n\n", attr(x, "cache_dir"),
              format(round(sum(x$size_mb)), big.mark = ",")))
  print(as.data.frame(unclass(x))[, c("part", "size_mb", "if_deleted")], row.names = FALSE, right = FALSE)
  invisible(x)
}

#' Free the space taken by the download cache
#'
#' Deletes parts of the cache. Nothing is lost that a later run cannot get
#' back: routing networks are rebuilt in about a minute, downloads are fetched
#' again. Results of finished runs (their own folders) are not touched. Only
#' the known parts of a ptcompeteR cache are deleted, never other files in
#' `cache_dir`.
#'
#' @param what Parts to delete: any of `"networks"` (the largest part, and the
#'   cheapest to rebuild), `"clips"` (OpenStreetMap and timetable files
#'   clipped to a study area), `"osm"`, `"gtfs"`, `"ghs"`, `"eurostat"`, or
#'   `"all"`. Default `"networks"`.
#' @param cache_dir Cache folder (default [pc_cache_dir()]).
#' @param ask Ask before deleting (default in interactive sessions).
#' @return The number of megabytes freed, invisibly.
#' @seealso [pc_cache_info()]
#' @export
#' @examples
#' # a throw-away cache with one routing network
#' cache <- file.path(tempdir(), "pc_cache_example")
#' dir.create(file.path(cache, "network_1234"), recursive = TRUE)
#' writeLines("x", file.path(cache, "network_1234", "network.dat"))
#' pc_cache_clear("networks", cache_dir = cache, ask = FALSE)
pc_cache_clear <- function(what = "networks", cache_dir = pc_cache_dir(), ask = interactive()) {
  what <- match.arg(what, c("networks", "clips", "osm", "gtfs", "ghs", "eurostat", "all"), several.ok = TRUE)
  if ("all" %in% what) what <- c("networks", "osm", "gtfs", "ghs", "eurostat")
  if (!dir.exists(cache_dir)) {
    cli::cli_alert_info("no cache at {.path {cache_dir}}")
    return(invisible(0))
  }
  parts <- pc_cache_parts()
  top <- list.files(cache_dir, full.names = TRUE)
  targets <- unlist(lapply(intersect(what, parts$part), function(p) top[grepl(parts$pattern[parts$part == p], basename(top))]))
  if ("clips" %in% what) {
    targets <- c(targets, list.files(file.path(cache_dir, c("osm", "gtfs")), "^clip_", full.names = TRUE))
  }
  targets <- unique(targets[file.exists(targets)])
  mb <- round(sum(pc_dir_size(targets)) / 1e6)
  if (!length(targets)) {
    cli::cli_alert_info("nothing to delete")
    return(invisible(0))
  }
  if (ask && !isTRUE(utils::askYesNo(sprintf("Delete %s (%s MB) from %s?", paste(what, collapse = ", "),
                                              format(mb, big.mark = ","), cache_dir), default = FALSE))) {
    return(invisible(0))
  }
  unlink(targets, recursive = TRUE)
  cli::cli_alert_success("freed {format(mb, big.mark = ',')} MB ({paste(what, collapse = ', ')})")
  invisible(mb)
}
