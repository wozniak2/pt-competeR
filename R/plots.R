# ---- palette and theme ------------------------------------------------------------------------------

#' Colours of the PT investment priority classes
#'
#' Validated for colour-vision deficiencies on light backgrounds with all four
#' classes on screen together (every pair: CVD Delta E >= 9.2, normal vision
#' >= 17.3, OKLab x 100). The two high-priority classes share the warm family;
#' "unexplained car dominance", a different kind of problem, is violet.
#' @return A named character vector of hex colours.
#' @export
pc_palette <- function() {
  c("High priority - no nearby stop" = "#b3261e", "High priority - infrequent service" = "#eb6834",
    "Medium priority" = "#1baf7a", "Unexplained car dominance" = "#6250d6")
}

pc_ink <- c(primary = "#0b0b0b", secondary = "#52514e", muted = "#8a8984", grid = "#e8e6e1",
            surface = "#fcfcfb", region = "#f2f1ee", core = "#dddbd5", series = "#2a78d6")

pc_theme <- function(base_size = 11) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(text = ggplot2::element_text(colour = pc_ink[["primary"]]),
                   plot.title = ggplot2::element_text(face = "bold", size = base_size * 1.25),
                   plot.subtitle = ggplot2::element_text(colour = pc_ink[["secondary"]], margin = ggplot2::margin(b = 8)),
                   plot.caption = ggplot2::element_text(colour = pc_ink[["muted"]], size = base_size * 0.8, hjust = 0),
                   axis.text = ggplot2::element_text(colour = pc_ink[["secondary"]]),
                   axis.title = ggplot2::element_text(colour = pc_ink[["secondary"]], size = base_size * 0.9),
                   panel.grid.minor = ggplot2::element_blank(),
                   panel.grid.major = ggplot2::element_line(colour = pc_ink[["grid"]], linewidth = 0.3),
                   strip.text = ggplot2::element_text(face = "bold", hjust = 0, colour = pc_ink[["primary"]]),
                   plot.background = ggplot2::element_rect(fill = pc_ink[["surface"]], colour = NA),
                   legend.text = ggplot2::element_text(colour = pc_ink[["secondary"]]))
}

# ---- map --------------------------------------------------------------------------------------------

#' Map of the PT investment priority typology
#'
#' Residential cells in the four priority classes on the commuting region,
#' with the core city in grey, a scale bar and (by default) a subtitle with
#' the number of residents in high-priority areas. The view is zoomed to the
#' region's main land area, so small offshore islands that belong to a
#' municipality do not shrink the map.
#'
#' @param origins Output of [pc_typology()] (or `res$origins`).
#' @param area A [pc_area()] object (or `res$area`).
#' @param title Optional title.
#' @param subtitle Subtitle; `NULL` for an automatic one, `NA` for none.
#' @param cell Size of the origin cells (m); by default taken from the origins
#'   (200, or more where [pc_cells()] merged them).
#' @param legend `"bottom"`, `"right"` or `"none"`.
#' @return A ggplot object.
#' @export
pc_map <- function(origins, area, title = NULL, subtitle = NULL, cell = NULL, legend = "bottom") {
  if (is.null(cell)) cell <- if (!is.null(attr(origins, "cell"))) attr(origins, "cell") else 200
  if (!requireNamespace("ggplot2", quietly = TRUE)) stop("pc_map() needs ggplot2")
  pal <- pc_palette(); lv <- names(pal)
  o <- origins[!is.na(origins$priority) & origins$priority %in% lv, ]
  o <- sf::st_sf(priority = factor(o$priority, levels = lv),
                 geometry = sf::st_buffer(sf::st_geometry(o), cell / 2, endCapStyle = "SQUARE"))
  if (is.null(subtitle)) {
    w <- origins$pop; hp <- !is.na(origins$priority) & origins$priority %in% lv[1:2]
    subtitle <- sprintf("%s residents (%.0f%%) live in high-priority areas",
                        format(round(sum(w[hp]), -2), big.mark = ","), 100 * sum(w[hp]) / sum(w))
  }
  if (identical(subtitle, NA)) subtitle <- NULL
  parts <- sf::st_cast(sf::st_union(area$region), "POLYGON")
  main <- parts[which.max(as.numeric(sf::st_area(parts)))]
  bb <- sf::st_bbox(c(main, sf::st_geometry(sf::st_buffer(origins, 500))))
  # scale bar: a round length of about a fifth of the map width, bottom left
  w <- unname(bb[3] - bb[1]); km <- c(1, 2, 5, 10, 20, 50); len <- km[max(which(km * 1000 <= w / 5), 1)] * 1000
  x0 <- unname(bb[1]) + 0.03 * w; y0 <- unname(bb[2]) + 0.03 * unname(bb[4] - bb[2])
  bar <- data.frame(x = c(x0, x0 + len / 2), xend = c(x0 + len / 2, x0 + len), y = y0,
                    fill = c(pc_ink[["primary"]], pc_ink[["surface"]]))
  ggplot2::ggplot() +
    ggplot2::geom_sf(data = sf::st_sf(geometry = area$region), fill = pc_ink[["region"]], colour = "#b9b7b0", linewidth = 0.3) +
    ggplot2::geom_sf(data = sf::st_sf(geometry = area$core), fill = pc_ink[["core"]], colour = "#6f6d67", linewidth = 0.35) +
    ggplot2::geom_sf(data = o, ggplot2::aes(fill = priority), colour = NA) +
    ggplot2::annotate("rect", xmin = bar$x, xmax = bar$xend, ymin = y0, ymax = y0 + len / 25,
                      fill = bar$fill, colour = pc_ink[["primary"]], linewidth = 0.3) +
    ggplot2::annotate("text", x = x0 + len / 2, y = y0 + len / 25, label = paste(len / 1000, "km"),
                      vjust = -0.6, size = 3, colour = pc_ink[["secondary"]]) +
    ggplot2::scale_fill_manual(values = pal, name = NULL, drop = FALSE) +
    ggplot2::coord_sf(xlim = bb[c(1, 3)], ylim = bb[c(2, 4)], expand = TRUE, datum = NA) +
    ggplot2::labs(title = title, subtitle = subtitle) +
    pc_theme() +
    ggplot2::theme(axis.text = ggplot2::element_blank(), axis.title = ggplot2::element_blank(),
                   panel.grid.major = ggplot2::element_blank(), legend.position = legend,
                   plot.title = ggplot2::element_text(hjust = 0.5), plot.subtitle = ggplot2::element_text(hjust = 0.5)) +
    ggplot2::guides(fill = ggplot2::guide_legend(ncol = 2, override.aes = list(colour = NA)))
}
utils::globalVariables("priority")

# ---- charts -----------------------------------------------------------------------------------------

#' PT/car ratio by trip length
#'
#' Median PT/car travel-time ratio (line) and its interquartile range (band)
#' by straight-line distance between home and work, over the pairs with a PT
#' itinerary. In the reference study PT was least competitive on short trips,
#' where fixed walking and waiting times weigh most.
#'
#' @param od Output of [pc_ratio()] (needs `euclid_km` from [pc_congestion()]),
#'   or a [pc_run()] result.
#' @param bin_km Width of the distance bins.
#' @param title Optional title.
#' @return A ggplot object.
#' @export
pc_plot_distance <- function(od, bin_km = 2, title = NULL) {
  if (is.list(od) && !is.data.frame(od)) od <- od$od
  x <- od[!is.na(od$ratio) & !is.na(od$euclid_km), c("euclid_km", "ratio")]
  x$bin <- floor(x$euclid_km / bin_km) * bin_km + bin_km / 2
  s <- do.call(rbind, lapply(split(x$ratio, x$bin), function(r) {
    q <- stats::quantile(r, c(0.25, 0.5, 0.75)); data.frame(n = length(r), lo = q[[1]], med = q[[2]], hi = q[[3]])
  }))
  s$km <- as.numeric(rownames(s)); s <- s[s$n >= 100, ]
  ggplot2::ggplot(s, ggplot2::aes(km, med)) +
    ggplot2::geom_hline(yintercept = c(1, 1.5), colour = pc_ink[["muted"]], linewidth = 0.4, linetype = c("solid", "dashed")) +
    ggplot2::annotate("text", x = min(s$km), y = c(1, 1.5), label = c("parity (PT as fast as car)", "comparable (1.5 \u00d7 car)"),
                      hjust = 0, vjust = -0.5, size = 3, colour = pc_ink[["muted"]]) +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = lo, ymax = hi), fill = pc_ink[["series"]], alpha = 0.18) +
    ggplot2::geom_line(colour = pc_ink[["series"]], linewidth = 0.9) +
    ggplot2::geom_point(colour = pc_ink[["series"]], size = 1.6) +
    ggplot2::scale_y_continuous(limits = c(0, NA), expand = ggplot2::expansion(mult = c(0, 0.05))) +
    ggplot2::labs(title = title, x = "Straight-line distance home - work (km)", y = "PT time / car time",
                  subtitle = "Median and interquartile range of home-work pairs with a PT itinerary") +
    pc_theme()
}
utils::globalVariables(c("km", "med", "lo", "hi"))

#' Compare cities on the headline indicators
#'
#' Small multiples, one panel per indicator, one row per city.
#'
#' @param x Output of [pc_compare_cities()] or rows of [pc_city_summary()].
#' @param title Optional title.
#' @return A ggplot object.
#' @export
pc_plot_cities <- function(x, title = NULL) {
  ind <- c(pct_pairs_comparable = "Home-work pairs where PT is comparable to the car (%)",
           pct_residents_high_priority = "Residents in high-priority areas (%)",
           pct_residents_no_pt = "Residents with no PT route to the city (%)",
           jobs_pt_vs_car_60min = "Jobs within 60 min: PT as % of car")
  x <- as.data.frame(x)
  x$jobs_pt_vs_car_60min <- 100 * x$jobs_pt_vs_car_60min
  lev <- x$city[order(x$pct_pairs_comparable)]
  d <- do.call(rbind, lapply(names(ind), function(k) data.frame(city = factor(x$city, levels = lev), value = x[[k]],
                                                                 indicator = factor(ind[[k]], levels = ind))))
  p <- ggplot2::ggplot(d, ggplot2::aes(value, city)) +
    ggplot2::geom_segment(ggplot2::aes(x = 0, xend = value, yend = city), colour = pc_ink[["grid"]], linewidth = 1.2) +
    ggplot2::geom_point(colour = pc_ink[["series"]], size = 2.6) +
    ggplot2::facet_wrap(~indicator, scales = "free_x", ncol = 2) +
    ggplot2::scale_x_continuous(limits = c(0, NA), expand = ggplot2::expansion(mult = c(0, 0.18))) +
    ggplot2::labs(title = title, x = NULL, y = NULL) +
    pc_theme() + ggplot2::theme(panel.grid.major.y = ggplot2::element_blank(),
                                panel.spacing.x = ggplot2::unit(2.5, "lines"), panel.spacing.y = ggplot2::unit(1.2, "lines"))
  if (nrow(x) <= 12) p <- p + ggplot2::geom_text(ggplot2::aes(label = sprintf("%.1f", value)), hjust = -0.35, size = 3,
                                                 colour = pc_ink[["secondary"]])
  p
}
utils::globalVariables(c("value", "city", "indicator"))

# ---- console summary of a run -----------------------------------------------------------------------

#' @export
print.pc_result <- function(x, ...) {
  s <- x$summary
  cli::cli_rule(left = paste("ptcompeteR", if (!is.null(s$city) && !is.na(s$city)) paste("\u2014", s$city) else ""))
  cli::cli_text("Routing day {.val {s$date}} \u00b7 region {s$region_km2} km\u00b2 \u00b7 core {s$core_km2} km\u00b2")
  cli::cli_text("{format(s$origins, big.mark = ',')} residential cells \u00d7 {format(s$destinations, big.mark = ',')} workplace blocks ",
                "= {format(s$pairs, big.mark = ',')} pairs ({s$pct_residents_kept}% of residents)")
  cli::cli_text("Median PT {s$median_pt_min} min vs car {s$median_car_min} min \u00b7 median ratio {s$median_ratio}")
  cli::cli_text("PT comparable to the car on {.strong {s$pct_pairs_comparable}%} of pairs; ",
                "{.strong {s$pct_residents_high_priority}%} of residents in high-priority areas")
  if (!is.null(s$data_quality) && !is.na(s$data_quality)) {
    msg <- sprintf("Input data %s: %s%% of residents within 1 km of a served stop, car reaches %s%%", s$data_quality,
                   s$pt_coverage_pct, s$car_coverage_pct)
    if (s$data_quality == "good") cli::cli_alert_success(msg) else cli::cli_alert_warning(msg)
  }
  tab <- attr(x$origins, "summary")
  if (!is.null(tab)) {
    tab <- tab[tab$priority != "Low priority", ]
    for (i in seq_len(nrow(tab))) cli::cli_text("  {.field {tab$priority[i]}}: {format(tab$residents[i], big.mark = ',')} residents in {tab$cells[i]} cells")
  }
  cli::cli_text("{.emph pc_map(res$origins, res$area)} \u00b7 {.emph res$units} \u00b7 {.emph res$drivers$impacts}")
  invisible(x)
}
