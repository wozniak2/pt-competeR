#' Where more frequent service would help most: geographically weighted regression
#'
#' Fits a geographically weighted regression (GWR) of the origin PT/car ratio
#' on the predictors of [pc_drivers()], as in the reference study, and returns
#' the local effect of one of them, by default the departures at the nearest
#' stop. Where the local coefficient is most negative, more frequent service at
#' the nearest stop goes with the largest fall of the ratio: these are the
#' areas that would benefit most from higher departure frequency.
#'
#' The model is fitted on the origin cells with a bisquare kernel and an
#' adaptive bandwidth (number of nearest origins) chosen by AICc. Neighbouring
#' cells often share their nearest stop, so on a fine grid AICc keeps falling
#' as the neighbourhood shrinks and the local models overfit; the search is
#' therefore limited to bandwidths of at least `min_share` of the origins
#' (the reference study selected 27%). For more than `max_search` origins the
#' bandwidth is selected on a random subsample and applied as the same share.
#' The rail dummy of [pc_drivers()] is left out: it is constant in most
#' neighbourhoods, which makes local fits singular. Local p-values with the
#' Fotheringham-Byrne adjustment for multiple tests
#' ([GWmodel::gwr.t.adjust()]) are returned but not used for the map.
#'
#' @param origins Output of [pc_typology()] (projected CRS), or a `pc_result`.
#'   Origins with no timetable data (`timetable_gap`) are left out.
#' @param predictors Predictor columns. Default: those of [pc_drivers()] except
#'   `nearest_is_rail` (`n_transfers`, `walk_share`, `daily_departures`,
#'   `dist_to_stop_m`, `origin_dist_centre_km`, `dest_dist_centre_km`, `pop`).
#' @param focus The predictor whose local effect is mapped. Default `"daily_departures"`.
#' @param per Change in `focus` the benefit refers to (default: 10 more
#'   departures a day).
#' @param min_share Smallest bandwidth searched, as a share of the origins. Default `0.25`.
#' @param max_search Largest number of origins used for the bandwidth search. Default `4000`.
#' @return An object of class `pc_gwr`: a list with `origins` (sf: `id`,
#'   `pop`, `ratio`, `coef`, `se`, `t`, `p_adj`, `benefit` = fall of the ratio
#'   for `per` more of `focus`, and `class`, quarters of the benefit), `summary`
#'   (residents and benefit range per class), `bandwidth` (origins and share),
#'   `r2` (GWR and OLS), `focus`, `per` and the GWmodel `model`.
#' @export
#' @examples
#' if (requireNamespace("GWmodel", quietly = TRUE)) {
#'   o <- pc_typology(pc_origins(livorno$od, livorno$cells, livorno$area), livorno$stops)
#'   gw <- pc_gwr(o)
#'   gw$summary
#' }
pc_gwr <- function(origins, predictors = c("n_transfers", "walk_share", "daily_departures", "dist_to_stop_m",
                                           "origin_dist_centre_km", "dest_dist_centre_km", "pop"),
                   focus = "daily_departures", per = 10, min_share = 0.25, max_search = 4000) {
  if (!requireNamespace("GWmodel", quietly = TRUE)) stop("pc_gwr() needs the GWmodel package")
  if (inherits(origins, "pc_result")) origins <- origins$origins
  if (isTRUE(sf::st_is_longlat(origins))) stop("pc_gwr() needs projected coordinates (metres)")
  if (!focus %in% predictors) stop("`focus` must be one of the predictors")
  o <- origins[pc_model_rows(origins), ]
  d <- as.data.frame(sf::st_drop_geometry(o))
  miss <- setdiff(c("ratio", predictors), names(d))
  if (length(miss)) stop("missing columns: ", paste(miss, collapse = ", "))
  ok <- stats::complete.cases(d[, c("ratio", predictors)])
  o <- o[ok, ]; d <- d[ok, ]
  n <- nrow(d)
  need <- 10 * (length(predictors) + 1)
  if (n < need) stop(sprintf("only %d origins with PT; a local regression with %d predictors needs %d", n, length(predictors), need))
  const <- predictors[vapply(predictors, function(p) stats::var(d[[p]]) == 0, logical(1))]
  if (focus %in% const) stop("`", focus, "` does not vary in this region")
  predictors <- setdiff(predictors, const)
  xy <- sf::st_coordinates(suppressWarnings(sf::st_centroid(sf::st_geometry(o))))
  # bandwidth: AICc over neighbourhood sizes from min_share to all origins (singular local fits count as Inf)
  s <- if (n > max_search) sort(sample.int(n, max_search)) else seq_len(n)
  X <- cbind(1, as.matrix(d[s, predictors])); Y <- d$ratio[s]; m_s <- length(s)
  cand <- unique(round(m_s * seq(min_share, 1, length.out = 16)))
  aicc <- vapply(cand, function(bw) {
    r <- NA_real_
    v <- tryCatch(utils::capture.output(r <- GWmodel::gwr.aic(bw, X, Y, "bisquare", TRUE, xy[s, , drop = FALSE])),
                  error = function(e) NULL)
    if (is.null(v) || !is.finite(r)) Inf else r
  }, numeric(1))
  if (all(!is.finite(aicc))) stop("no bandwidth gives a non-singular local regression")
  share <- cand[which.min(aicc)] / m_s
  bw <- max(need, round(share * n))
  sp <- sf::as_Spatial(sf::st_sf(d[, c("ratio", predictors)], geometry = sf::st_geometry(o)))
  m <- GWmodel::gwr.basic(stats::reformulate(predictors, "ratio"), sp, bw = bw, kernel = "bisquare", adaptive = TRUE)
  adj <- GWmodel::gwr.t.adjust(m)$SDF
  coef <- m$SDF[[focus]]; se <- m$SDF[[paste0(focus, "_SE")]]
  benefit <- -coef * per
  # classes: quarters of the benefit where more service lowers the ratio
  lv <- c("Largest gain", "Large gain", "Moderate gain", "Small gain", "No gain")
  gain <- benefit > 0
  cls <- rep(lv[5], n)
  if (sum(gain) >= 4) {
    br <- stats::quantile(benefit[gain], c(0, .25, .5, .75, 1))
    cls[gain] <- lv[5 - findInterval(benefit[gain], br, rightmost.closed = TRUE, all.inside = TRUE)]
  } else if (any(gain)) cls[gain] <- lv[1]
  cls <- factor(cls, levels = lv)
  cells <- o[, intersect(c("id", "pop", "ratio", "priority"), names(o))]
  cells$coef <- coef; cells$se <- se; cells$t <- coef / se
  cells$p_adj <- adj[[paste0(focus, "_p_fb")]]
  cells$benefit <- benefit; cells$class <- cls
  pop <- d$pop
  # ranges with as few decimals as keep every class's two ends apart (at most 4)
  ends <- lapply(lv[-5], function(l) { b <- benefit[cls == l]; if (length(b)) range(b) else NULL })
  digits <- 2
  while (digits < 4 && any(vapply(ends, function(e) !is.null(e) && round(e[1], digits) == round(e[2], digits), logical(1)))) {
    digits <- digits + 1
  }
  fmt <- paste0("%.", digits, "f to %.", digits, "f")
  tab <- data.frame(class = lv, residents = vapply(lv, function(l) sum(pop[cls == l]), numeric(1)),
                    benefit_range = c(vapply(ends, function(e) if (is.null(e)) "" else sprintf(fmt, e[1], e[2]),
                                             character(1)), ""), row.names = NULL)
  message(sprintf("GWR on %d origins: bandwidth %d nearest origins (%.0f%%), R2 %.2f (OLS %.2f); %s lowers the ratio for %.0f%% of residents",
                  n, bw, 100 * bw / n, m$GW.diagnostic$gw.R2, summary(m$lm)$r.squared, focus, 100 * sum(pop[gain]) / sum(pop)))
  structure(list(origins = cells, summary = tab, bandwidth = c(origins = bw, share = bw / n),
                 r2 = c(gwr = m$GW.diagnostic$gw.R2, ols = summary(m$lm)$r.squared),
                 focus = focus, per = per, predictors = predictors, model = m),
            class = "pc_gwr")
}

#' @export
print.pc_gwr <- function(x, ...) {
  cat(sprintf("<pc_gwr> local effect of %s: %d origins, bandwidth %d (%.0f%%), R2 %.2f (OLS %.2f)\n",
              x$focus, nrow(x$origins), x$bandwidth[["origins"]], 100 * x$bandwidth[["share"]], x$r2[["gwr"]], x$r2[["ols"]]))
  cat(sprintf("benefit = fall of the PT/car ratio for %g more %s\n", x$per, x$focus))
  print(x$summary, row.names = FALSE)
  invisible(x)
}
