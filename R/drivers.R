#' Drivers of the origin PT/car ratio
#'
#' Fits OLS, a spatial error model (SEM) and a spatial Durbin model (SDM) of
#' the job-weighted origin ratio, with k-nearest-neighbour weights, and
#' decomposes the SDM effects into direct, indirect and total impacts. For
#' speed the spatial models use the sparse LU log-determinant and the impacts
#' use simulated traces instead of eigenvalues.
#'
#' @param origins Output of [pc_typology()] (needs the stop variables). Origins
#'   without a PT itinerary and those with no timetable data (`timetable_gap`)
#'   are left out.
#' @param predictors Predictor columns. Default: transfers, walking share,
#'   departures at the nearest stop, distance to the nearest stop, distances of
#'   origin and destinations to the centre, residents, rail at the nearest stop.
#' @param k Neighbours. Default `8`.
#' @param R Simulations for the impact p-values. Default `500`.
#' @return A list with `ols`, `sem`, `sdm` model objects, a `comparison`
#'   data.frame (AIC, log-likelihood) and `impacts` (direct, indirect, total
#'   effects with p-values).
#' @export
#' @examples
#' if (requireNamespace("spatialreg", quietly = TRUE)) {
#'   o <- pc_typology(pc_origins(livorno$od, livorno$cells, livorno$area), livorno$stops)
#'   d <- pc_drivers(o, R = 100)
#'   d$impacts
#' }
pc_drivers <- function(origins, predictors = c("n_transfers", "walk_share", "daily_departures", "dist_to_stop_m",
                                               "origin_dist_centre_km", "dest_dist_centre_km", "pop", "nearest_is_rail"),
                       k = 8, R = 500) {
  if (!requireNamespace("spatialreg", quietly = TRUE)) stop("pc_drivers() needs the spatialreg package")
  use <- pc_model_rows(origins)
  d <- sf::st_drop_geometry(origins[use, ])
  d$nearest_is_rail <- as.numeric(d$nearest_is_rail)
  miss <- setdiff(predictors, names(d))
  if (length(miss)) stop("missing predictors: ", paste(miss, collapse = ", "))
  ok <- stats::complete.cases(d[, c("ratio", predictors)])
  d <- d[ok, ]
  # a predictor without variation (e.g. no rail stop anywhere in the region) cannot be estimated
  const <- predictors[vapply(predictors, function(p) stats::var(as.numeric(d[[p]])) == 0, logical(1))]
  if (length(const)) {
    message("pc_drivers: dropped constant predictor(s): ", paste(const, collapse = ", "))
    predictors <- setdiff(predictors, const)
  }
  f <- stats::reformulate(predictors, "ratio")
  ols <- stats::lm(f, d)
  # spatial models need enough origins: with fewer than ~10 per parameter they are not identified
  min_n <- max(50, 10 * (2 * length(predictors) + 2))
  sem <- sdm <- imp <- NULL
  if (nrow(d) < min_n) {
    message(sprintf("pc_drivers: %d origins with PT are too few for the spatial models (need %d); OLS only", nrow(d), min_n))
  } else {
    xy <- sf::st_coordinates(origins[use, ][ok, ])
    lw <- spdep::nb2listw(spdep::knn2nb(spdep::knearneigh(xy, k = k)), style = "W")
    fit <- tryCatch({
      sem <- spatialreg::errorsarlm(f, d, lw, method = "LU")
      sdm <- spatialreg::lagsarlm(f, d, lw, type = "Durbin", method = "LU")
      tr <- spatialreg::trW(methods::as(lw, "CsparseMatrix"), type = "mult")
      im <- spatialreg::impacts(sdm, tr = tr, R = R)
      sm <- summary(im, zstats = TRUE, short = TRUE)
      imp <- data.frame(predictor = predictors, direct = im$res$direct, indirect = im$res$indirect, total = im$res$total,
                        p_direct = sm$pzmat[, "Direct"], p_indirect = sm$pzmat[, "Indirect"], p_total = sm$pzmat[, "Total"])
      TRUE
    }, error = function(e) { message("pc_drivers: spatial models failed (", conditionMessage(e), "); OLS only"); FALSE })
    if (!fit) sem <- sdm <- imp <- NULL
  }
  mods <- list(OLS = ols, SEM = sem, SDM = sdm); mods <- mods[!vapply(mods, is.null, logical(1))]
  cmp <- data.frame(model = names(mods), AIC = vapply(mods, stats::AIC, numeric(1)),
                    logLik = vapply(mods, function(m) as.numeric(stats::logLik(m)), numeric(1)), row.names = NULL)
  list(ols = ols, sem = sem, sdm = sdm, comparison = cmp, impacts = imp, n = nrow(d))
}

# origins whose ratio enters the models: with a PT itinerary and not in a timetable gap (see pc_typology())
pc_model_rows <- function(origins) {
  use <- !origins$no_pt
  gap <- use & pc_gap(origins)
  if (any(gap)) message(sprintf("%s origin cells with no timetable data left out of the models", format(sum(gap), big.mark = ",")))
  use & !gap
}

# cells in a timetable gap (FALSE for results saved before the column existed)
pc_gap <- function(origins) {
  if (is.null(origins$timetable_gap)) rep(FALSE, nrow(origins)) else origins$timetable_gap %in% TRUE
}
