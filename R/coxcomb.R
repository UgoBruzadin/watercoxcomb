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
#' cv <- paper(c(-6, 6), c(-6, 6))
#' coxcomb_wash(v, cols = c(a = "#7E9DA6", b = "#D66F5A"),
#'              labels = month.abb[1:6])
#' graphics::par(cv$oldpar)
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
    pal <- watercolor_pal()(length(washed))
    cols <- stats::setNames(pal, washed)
  }
  if (is.null(scale)) scale <- 1 / sqrt(max(values))
  lay <- coxcomb_layout(values, x0, y0, scale, start, clockwise, glaze,
                        outline, labels, label_min)

  for (w in lay$washes)
    wash_polygon(w$x, w$y, col = cols[[w$series]], density = density,
                 granulation = granulation, draw = FALSE)
  paint()
  for (o in lay$outlines) {
    graphics::polygon(o$x, o$y, col = with_alpha(ink, 0.07), border = NA)
    ink_line(o$x, o$y, col = ink, wobble = lay$rmax * 0.004)
  }
  if (!is.null(lay$labels)) {
    l <- lay$labels
    for (i in seq_len(nrow(l)))
      graphics::text(l$x[i], l$y[i], l$label[i], srt = l$angle[i], col = ink,
                     family = family, font = 3, cex = cex)
  }
  invisible(lay$r)
}

# Geometry shared by coxcomb_wash() and the ggplot2 geom: the wedges to wash
# (largest first within each sector), the inked outline paths, and where the
# labels go.
coxcomb_layout <- function(values, x0, y0, scale, start = pi, clockwise = TRUE,
                           glaze = TRUE, outline = NULL, labels = NULL,
                           label_min = 0.35) {
  n <- nrow(values)
  washed <- setdiff(colnames(values), outline)
  step <- 2 * pi / n * if (clockwise) -1 else 1
  r <- scale * sqrt(values)
  rmax <- max(r, 0)

  washes <- list()
  for (i in seq_len(n)) {
    a1 <- start + (i - 1) * step; a2 <- a1 + step
    ord <- washed[order(-values[i, washed])]
    for (j in seq_along(ord)) {
      s <- ord[j]
      if (r[i, s] <= 0) next
      r_in <- if (!glaze && j < length(ord)) r[i, ord[j + 1]] else 0
      w <- wedge_xy(x0, y0, r[i, s], a1, a2, r_in)
      washes[[length(washes) + 1]] <- list(x = w$x, y = w$y, series = s)
    }
  }

  outlines <- lapply(outline, function(s) {
    a <- as.vector(sapply(seq_len(n), function(i)
      seq(start + (i - 1) * step, start + i * step, length.out = 12)))
    rr <- rep(r[, s], each = 12)
    list(x = x0 + rr * cos(a), y = y0 + rr * sin(a), series = s)
  })

  lab <- NULL
  if (!is.null(labels)) {
    mid <- start + (seq_len(n) - 0.5) * step
    rr <- pmax(apply(r, 1, max), label_min * rmax) + 0.06 * rmax
    deg <- (mid * 180 / pi - 90) %% 360
    deg <- ifelse(deg > 90 & deg < 270, deg - 180, deg)
    lab <- data.frame(x = x0 + rr * cos(mid), y = y0 + rr * sin(mid),
                      angle = deg, label = as.character(labels))
  }
  list(washes = washes, outlines = outlines, labels = lab, r = r, rmax = rmax)
}
