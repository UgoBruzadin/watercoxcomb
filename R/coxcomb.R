wedge_xy <- function(x0, y0, r, a1, a2, r_in = 0) {
  a <- seq(a1, a2, length.out = max(4, ceiling(abs(a2 - a1) / (pi / 60))))
  if (r_in <= 0) return(list(x = c(x0, x0 + r * cos(a)), y = c(y0, y0 + r * sin(a))))
  list(x = x0 + c(r * cos(a), r_in * cos(rev(a))),
       y = y0 + c(r * sin(a), r_in * sin(rev(a))))
}

#' Draw a watercolor coxcomb (polar area diagram)
#'
#' Draws one rose in the style of Florence Nightingale's 1858 diagram on the
#' current base-graphics device (for example, after [paper()]). Every row of
#' `values` is a sector and every column is a series.
#'
#' Wedges are **area-true**: a wedge's radius is `scale * sqrt(value)`, so its
#' area, not its length, is proportional to the value. That is how
#' Nightingale drew them, and it is easy to get wrong with `coord_polar()`.
#' As in her diagram, the series are overlaid rather than stacked: within
#' each sector the largest wedge is painted first, at the back.
#'
#' @param values Numeric matrix or data frame of non-negative values; rows
#'   are sectors, columns are series.
#' @param x0,y0 Centre of the rose, in user units.
#' @param scale Radius per square-root unit of value. Give several roses the
#'   same `scale` to make them comparable.
#' @param cols Named pigment colours, one per washed series.
#' @param outline Names of the columns drawn as an inked outline instead of a
#'   wash (Nightingale's black lines). `NULL` draws none.
#' @param labels Sector labels, or `NULL` for none.
#' @param start Angle in radians where the first sector begins (`pi` is
#'   9 o'clock).
#' @param clockwise Direction the sectors run in.
#' @param glaze If `TRUE`, smaller wedges are glazed over larger ones, and
#'   overlapping colours mix as real pigments do (blue under red turns
#'   brownish). If `FALSE`, each larger wedge is painted only as the ring
#'   outside the next smaller one, so every colour stays clean, as in
#'   Nightingale's manuscript.
#' @param density,granulation Passed to [wash_polygon()].
#' @param ink Colour for outlines and labels.
#' @param family,cex Font family and size of the labels.
#' @param label_min Smallest radius a label sits at, as a fraction of the
#'   largest wedge, so labels on tiny wedges do not crowd the centre.
#' @return The radii as a matrix, invisibly.
#' @examples
#' v <- cbind(a = c(5, 9, 14, 20, 12, 6), b = c(2, 3, 6, 4, 8, 3))
#' paper(c(-6, 6), c(-6, 6))
#' coxcomb_wash(v, cols = c(a = "#7E9DA6", b = "#D66F5A"),
#'              labels = month.abb[1:6])
#' @export
coxcomb_wash <- function(values, x0 = 0, y0 = 0, scale = NULL,
                         cols = NULL, outline = NULL, labels = rownames(values),
                         start = pi, clockwise = TRUE, glaze = TRUE, density = 0.7,
                         granulation = 0.35,
                         ink = "#2B2520", family = "serif", cex = 0.9,
                         label_min = 0.35) {
  values <- as.matrix(values)
  if (any(values < 0, na.rm = TRUE)) stop("`values` must be non-negative.")
  values[is.na(values)] <- 0
  if (is.null(colnames(values))) colnames(values) <- paste0("V", seq_len(ncol(values)))
  washed <- setdiff(colnames(values), outline)
  if (is.null(cols)) {
    pal <- nightingale_palette()
    cols <- stats::setNames(rep(unname(pal[c("disease", "wounds", "other")]),
                                length.out = length(washed)), washed)
  }
  if (is.null(scale)) scale <- 1 / sqrt(max(values))

  n <- nrow(values)
  step <- 2 * pi / n * if (clockwise) -1 else 1
  r <- scale * sqrt(values)

  # Washes: within each sector, the largest series goes down first.
  for (i in seq_len(n)) {
    a1 <- start + (i - 1) * step; a2 <- a1 + step
    ord <- washed[order(-values[i, washed])]
    for (j in seq_along(ord)) {
      s <- ord[j]
      if (r[i, s] <= 0) next
      r_in <- if (!glaze && j < length(ord)) r[i, ord[j + 1]] else 0
      w <- wedge_xy(x0, y0, r[i, s], a1, a2, r_in)
      wash_polygon(w$x, w$y, col = cols[[s]], density = density,
                   granulation = granulation, draw = FALSE)
    }
  }
  paint()

  # Inked outlines: one continuous stepped path per series, like the original.
  for (s in outline) {
    px <- py <- numeric(0)
    for (i in seq_len(n)) {
      a1 <- start + (i - 1) * step
      a <- seq(a1, a1 + step, length.out = 12)
      px <- c(px, x0 + r[i, s] * cos(a)); py <- c(py, y0 + r[i, s] * sin(a))
    }
    graphics::polygon(px, py, col = with_alpha(ink, 0.07), border = NA)
    ink_line(px, py, col = ink, wobble = max(r) * 0.004)
  }

  # Labels follow the rim and are turned so they read from below.
  if (!is.null(labels)) {
    rmax <- max(r)
    for (i in seq_len(n)) {
      mid <- start + (i - 0.5) * step
      rr <- max(max(r[i, ]), label_min * rmax) + 0.06 * rmax
      deg <- (mid * 180 / pi - 90) %% 360
      if (deg > 90 && deg < 270) deg <- deg - 180
      graphics::text(x0 + rr * cos(mid), y0 + rr * sin(mid), labels[i],
                     srt = deg, col = ink, family = family, font = 3, cex = cex)
    }
  }
  invisible(r)
}
