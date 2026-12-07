#' GHSL tiles covering the study area
#'
#' GHSL R2023A global layers at 100 m are distributed in 1,000 km tiles of the
#' Mollweide projection (ESRI:54009), named `R<row>_C<col>`.
#' @param area A [pc_area()] object, or any sf/sfc object.
#' @return Character vector of tile ids.
#' @seealso [pc_ghsl_download()]
#' @export
#' @examples
#' pc_ghsl_tiles(livorno$area)
pc_ghsl_tiles <- function(area) {
  g <- if (inherits(area, "pc_area")) area$region else sf::st_geometry(area)
  b <- unname(as.numeric(sf::st_bbox(sf::st_transform(g, "ESRI:54009"))))
  cols <- seq(floor((b[1] + 18041000) / 1e6) + 1, floor((b[3] + 18041000) / 1e6) + 1)
  rows <- seq(floor((9e6 - b[4]) / 1e6) + 1, floor((9e6 - b[2]) / 1e6) + 1)
  tg <- expand.grid(row = rows, col = cols)
  paste0("R", tg$row, "_C", tg$col)
}

pc_ghs_url <- function(product, epoch, tile) {
  base <- "https://jeodpp.jrc.ec.europa.eu/ftp/jrc-opendata/GHSL"
  switch(product,
    pop = sprintf("%s/GHS_POP_GLOBE_R2023A/GHS_POP_E%d_GLOBE_R2023A_54009_100/V1-0/tiles/GHS_POP_E%d_GLOBE_R2023A_54009_100_V1_0_%s.zip",
                  base, epoch, epoch, tile),
    nres = sprintf("%s/GHS_BUILT_V_GLOBE_R2023A/GHS_BUILT_V_NRES_E%d_GLOBE_R2023A_54009_100/V1-0/tiles/GHS_BUILT_V_NRES_E%d_GLOBE_R2023A_54009_100_V1_0_%s.zip",
                   base, epoch, epoch, tile),
    stop("product must be 'pop' or 'nres'"))
}

#' Download GHSL population or non-residential volume for the study area
#'
#' Downloads the 100 m tiles of the Global Human Settlement Layer (GHSL,
#' release R2023A) that cover the region, crops and mosaics them, and writes
#' one GeoTIFF clipped to the region. Tiles are global, so one `dir` can serve
#' many cities; the clip is named by a key of the area. Existing files are
#' reused.
#'
#' The two products are
#' * GHS-POP, residents per 100 m cell:
#'   <https://human-settlement.emergency.copernicus.eu/ghs_pop2023.php>;
#' * GHS-BUILT-V, here its non-residential part, building volume in m3 per
#'   100 m cell: <https://human-settlement.emergency.copernicus.eu/ghs_buV2023.php>.
#'
#' Epochs run from 1975 to 2030 in steps of 5 years; 2025 and 2030 are
#' projections. All GHSL data: <https://human-settlement.emergency.copernicus.eu/download.php>.
#'
#' @param area A [pc_area()] object.
#' @param product `"pop"` (GHS-POP, residents per 100 m cell) or `"nres"`
#'   (GHS-BUILT-V non-residential building volume, m3 per 100 m cell). Default `"pop"`.
#' @param dir Folder for the downloaded tiles and the clipped raster (created if
#'   missing). The analysis functions use `file.path(pc_cache_dir(), "ghs")`.
#' @param epoch GHSL epoch, 1975 to 2030 in steps of 5. Default 2025.
#' @param timeout Download timeout in seconds. Default 1800.
#' @return Path to the clipped GeoTIFF (Mollweide, ESRI:54009).
#' @seealso [pc_ghsl_tiles()], [pc_population()], [pc_workplaces()]
#' @export
#' @examples
#' \dontrun{
#' # downloads GHSL tiles (about 100 MB each)
#' pop <- pc_ghsl_download(livorno$area, "pop", dir = tempdir())
#' pop_2010 <- pc_ghsl_download(livorno$area, "pop", dir = tempdir(), epoch = 2010)
#' }
pc_ghsl_download <- function(area, product = c("pop", "nres"), dir, epoch = 2025, timeout = 1800) {
  product <- match.arg(product)
  if (!inherits(area, "pc_area")) stop("`area` must be made with pc_area() or pc_find_city()")
  epoch <- as.integer(epoch)
  if (length(epoch) != 1 || !epoch %in% seq(1975L, 2030L, 5L)) stop("`epoch` must be one of 1975, 1980, ..., 2030")
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  out <- file.path(dir, sprintf("ghs_%s_E%d_clip_%s.tif", product, epoch, pc_key(area)))
  if (file.exists(out)) return(out)
  tiles <- pc_ghsl_tiles(area)
  tifs <- character(0)
  for (t in tiles) {
    url <- pc_ghs_url(product, epoch, t)
    tif <- file.path(dir, sub("\\.zip$", ".tif", basename(url)))
    if (!file.exists(tif)) {
      zf <- file.path(dir, basename(url))
      if (!pc_download(url, zf, timeout = timeout)) {
        warning("GHSL tile ", t, " not available (ocean or download error); skipped"); next
      }
      inner <- grep("\\.tif$", utils::unzip(zf, list = TRUE)$Name, value = TRUE)[1]
      # unzip aside in `dir` itself, then move into place: never a half-written tile, and no move
      # between file systems (the session's temporary folder may be on another one)
      tmp <- tempfile("ghs", tmpdir = dir); dir.create(tmp)
      utils::unzip(zf, files = inner, exdir = tmp, junkpaths = TRUE)
      moved <- pc_move(file.path(tmp, basename(inner)), tif)
      unlink(c(zf, tmp), recursive = TRUE)
      if (!moved) stop("could not write ", tif, "; check that `dir` is writable")
    }
    tifs <- c(tifs, tif)
  }
  if (!length(tifs)) stop("no GHSL tile could be downloaded")
  reg <- terra::vect(sf::st_transform(sf::st_buffer(area$region, 2000), "ESRI:54009"))
  rs <- lapply(tifs, function(f) terra::crop(terra::rast(f), reg, snap = "out"))
  r <- if (length(rs) == 1) rs[[1]] else do.call(terra::merge, rs)
  pc_write_atomic(out, function(p) terra::writeRaster(r, p, overwrite = TRUE, gdal = "COMPRESS=DEFLATE"))
}

#' Deprecated functions
#'
#' `pc_ghs_download()` and `pc_ghs_tiles()` were renamed [pc_ghsl_download()] and
#' [pc_ghsl_tiles()]; the old names still work, with a warning.
#' @param ... Arguments passed to the new function.
#' @keywords internal
#' @name ptcompeteR-deprecated
NULL

#' @rdname ptcompeteR-deprecated
#' @export
pc_ghs_download <- function(...) {
  .Deprecated("pc_ghsl_download", package = "ptcompeteR")
  pc_ghsl_download(...)
}

#' @rdname ptcompeteR-deprecated
#' @export
pc_ghs_tiles <- function(...) {
  .Deprecated("pc_ghsl_tiles", package = "ptcompeteR")
  pc_ghsl_tiles(...)
}
