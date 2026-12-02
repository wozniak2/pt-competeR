#' Drivers of the origin PT/car ratio
#'
#' Fits OLS, a spatial error model (SEM) and a spatial Durbin model (SDM) of
#' the job-weighted origin ratio, with k-nearest-neighbour weights, and
#' decomposes the SDM effects into direct, indirect and total impacts. For
#' speed the spatial models use the sparse LU log-determinant and the impacts
#' use simulated traces instead of eigenvalues.
#'
#' @param origins Output of [pc_typology()] (needs the stop variables).
#' @param predictors Predictor columns. Default: transfers, walking share,
#'   departures at the nearest stop, distance to the nearest stop, distances of
#'   origin and destinations to the centre, residents, rail at the nearest stop.
#' @param k Neighbours.
#' @param R Simulations for the impact p-values.
#' @return A list with `ols`, `sem`, `sdm` model objects, a `comparison`
#'   data.frame (AIC, log-likelihood) and `impacts` (direct, indirect, total
#'   effects with p-values).
#' @export
pc_drivers <- function(origins, predictors = c("n_transfers", "walk_share", "daily_departures", "dist_to_stop_m",
                                               "origin_dist_centre_km", "dest_dist_centre_km", "pop", "nearest_is_rail"),
                       k = 8, R = 500) {
  if (!requireNamespace("spatialreg", quietly = TRUE)) stop("pc_drivers() needs the spatialreg package")
  d <- sf::st_drop_geometry(origins[!origins$no_pt, ])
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
  xy <- sf::st_coordinates(origins[!origins$no_pt, ][ok, ])
  lw <- spdep::nb2listw(spdep::knn2nb(spdep::knearneigh(xy, k = k)), style = "W")
  f <- stats::reformulate(predictors, "ratio")
  ols <- stats::lm(f, d)
  sem <- spatialreg::errorsarlm(f, d, lw, method = "LU")
  sdm <- spatialreg::lagsarlm(f, d, lw, type = "Durbin", method = "LU")
  W <- methods::as(lw, "CsparseMatrix")
  tr <- spatialreg::trW(W, type = "mult")
  im <- spatialreg::impacts(sdm, tr = tr, R = R)
  sm <- summary(im, zstats = TRUE, short = TRUE)
  imp <- data.frame(predictor = predictors, direct = im$res$direct, indirect = im$res$indirect, total = im$res$total,
                    p_direct = sm$pzmat[, "Direct"], p_indirect = sm$pzmat[, "Indirect"], p_total = sm$pzmat[, "Total"])
  cmp <- data.frame(model = c("OLS", "SEM", "SDM"), AIC = c(stats::AIC(ols), stats::AIC(sem), stats::AIC(sdm)),
                    logLik = c(as.numeric(stats::logLik(ols)), as.numeric(stats::logLik(sem)), as.numeric(stats::logLik(sdm))))
  list(ols = ols, sem = sem, sdm = sdm, comparison = cmp, impacts = imp, n = nrow(d))
}
