#' Resample a closed polygon to evenly spaced vertices
#' @noRd
resample_polygon <- function(x, y, n = 30) {
  x <- c(x, x[1]); y <- c(y, y[1])
  seg <- sqrt(diff(x)^2 + diff(y)^2)
  s <- c(0, cumsum(seg))
  if (s[length(s)] == 0) return(list(x = x[1], y = y[1]))
  at <- seq(0, s[length(s)], length.out = n + 1)[-(n + 1)]
  list(x = stats::approx(s, x, at, ties = "ordered")$y,
       y = stats::approx(s, y, at, ties = "ordered")$y)
}

#' Recursive midpoint displacement (Tyler Hobbs' watercolor deformation)
#'
#' Every edge is split at its midpoint, and the midpoint is pushed by
#' Gaussian noise proportional to the edge length times a per-vertex
#' "wetness" weight, so some edges bleed far more than others.
#' @noRd
deform <- function(x, y, depth = 3, spread = 0.1, w = NULL) {
  if (is.null(w)) w <- pmin(stats::rexp(length(x)), 2)
  for (d in seq_len(depth)) {
    n  <- length(x)
    nx <- c(x[-1], x[1]); ny <- c(y[-1], y[1]); nw <- c(w[-1], w[1])
    len <- sqrt((nx - x)^2 + (ny - y)^2)
    wm  <- (w + nw) / 2
    mx  <- (x + nx) / 2 + stats::rnorm(n, 0, spread * len * wm)
    my  <- (y + ny) / 2 + stats::rnorm(n, 0, spread * len * wm)
    x <- as.vector(rbind(x, mx))
    y <- as.vector(rbind(y, my))
    w <- as.vector(rbind(w, pmin(wm * stats::runif(n, 0.7, 1.3), 2)))
  }
  list(x = x, y = y, w = w)
}

with_alpha <- function(col, alpha) {
  rgb <- grDevices::col2rgb(col) / 255
  grDevices::rgb(rgb[1, ], rgb[2, ], rgb[3, ], alpha)
}

#' Paint a polygon as a watercolor wash
#'
#' Draws a polygon on the current base-graphics device as dozens of
#' translucent, randomly deformed copies of itself. Overlapping layers build
#' up pigment in the middle while the edges stay soft and uneven, which is
#' the look of a real wash. A faint darker line along the edge imitates the
#' pigment that pools where a wash dries.
#'
#' @param x,y Polygon vertices (the polygon is closed automatically).
#' @param col Pigment colour.
#' @param layers Number of translucent layers. More layers give a denser,
#'   smoother wash.
#' @param alpha Opacity of each layer. Keep it at about 0.06 or more: PNG
#'   devices store colour in 8 bits, so stacking many fainter layers makes
#'   rounding errors drift every colour toward grey.
#' @param spread How far edges bleed, as a fraction of edge length.
#' @param depth Recursion depth of the per-layer deformation.
#' @param vertices Number of evenly spaced vertices the polygon is resampled
#'   to before it is deformed.
#' @param edge Opacity of the dried-pigment edge line; `0` turns it off.
#' @param pools Number of darker pools of pigment inside the wash, which
#'   give it the blotchy, uneven body of real watercolor; `0` turns them off.
#' @return The deformed base shape, invisibly.
#' @examples
#' plot.new(); plot.window(c(-1, 1), c(-1, 1), asp = 1)
#' set.seed(1)
#' a <- seq(0, 2 * pi, length.out = 60)
#' wash_polygon(cos(a), sin(a), col = "#7E9DA6")
#' @export
wash_polygon <- function(x, y, col, layers = 20, alpha = 0.07, spread = 0.12,
                         depth = 4, vertices = 30, edge = 0.12, pools = 4) {
  p <- resample_polygon(x, y, vertices)
  if (length(p$x) < 3) return(invisible(NULL))
  base <- deform(p$x, p$y, depth = 2, spread = spread * 1.3)
  b <- base
  for (i in seq_len(layers)) {
    # Every few layers the underlying shape shifts a little, like a second
    # wet pass with the brush, so the edge has several soft fronts.
    if (i %% 8 == 0) {
      b <- deform(p$x, p$y, depth = 2, spread = spread * 1.3,
                  w = base$w[seq(1, length(base$w), 4)])
    }
    q <- deform(b$x, b$y, depth = depth, spread = spread, w = b$w)
    graphics::polygon(q$x, q$y, border = NA,
                      col = with_alpha(col, alpha * stats::runif(1, 0.85, 1.25)))
  }
  # Pools: shrunken copies of the shape around random interior points.
  for (k in seq_len(pools)) {
    wt <- stats::rexp(length(p$x)); wt <- wt / sum(wt)
    cx <- sum(wt * p$x); cy <- sum(wt * p$y)
    s <- stats::runif(1, 0.25, 0.7)
    q <- deform(cx + s * (p$x - cx), cy + s * (p$y - cy), depth = 2, spread = spread)
    for (j in 1:3) {
      qq <- deform(q$x, q$y, depth = 3, spread = spread, w = q$w)
      graphics::polygon(qq$x, qq$y, border = NA, col = with_alpha(col, alpha))
    }
  }
  if (edge > 0) {
    dark <- grDevices::adjustcolor(col, red.f = 0.7, green.f = 0.7, blue.f = 0.7)
    q <- deform(base$x, base$y, depth = 2, spread = spread / 3, w = base$w)
    graphics::polygon(q$x, q$y, col = NA, border = with_alpha(dark, edge), lwd = 0.8)
  }
  invisible(base)
}

#' Draw a wobbly, hand-inked line
#'
#' @param x,y Path vertices.
#' @param col Ink colour.
#' @param lwd Line width.
#' @param wobble Amount of hand tremor, in user units.
#' @param closed Whether to close the path.
#' @param passes Number of overlaid strokes.
#' @return Nothing; called for its side effect.
#' @export
ink_line <- function(x, y, col = "#2B2520", lwd = 1.6, wobble = 0.015,
                     closed = TRUE, passes = 2) {
  if (closed) { x <- c(x, x[1]); y <- c(y, y[1]) }
  for (i in seq_len(passes)) {
    graphics::lines(x + stats::rnorm(length(x), 0, wobble),
                    y + stats::rnorm(length(y), 0, wobble),
                    col = with_alpha(col, 0.75), lwd = lwd)
  }
  invisible(NULL)
}
