#' Flick a splatter of paint onto the canvas
#'
#' A loaded brush flicked at the paper: a few larger drops near `x`, `y`,
#' scattered satellite droplets, and some drops stretched away from the
#' centre by the flick. Each drop dries with a darker rim.
#'
#' @param x,y Centre of the splatter in user units. `NULL` picks a random
#'   spot on the sheet.
#' @param col Pigment colour.
#' @param spread Radius the droplets scatter over, in user units.
#' @param n Number of droplets.
#' @param size Typical droplet radius in user units.
#' @param density Amount of pigment.
#' @param canvas,draw As in [wash_polygon()].
#' @return The canvas, invisibly.
#' @examples
#' cv <- paper(c(0, 4), c(0, 3))
#' splatter(2, 1.5, col = "#B5523B")
#' graphics::par(cv$oldpar)
#' @export
splatter <- function(x = NULL, y = NULL, col, spread = 0.6, n = 40, size = 0.03,
                     density = 0.9, canvas = current_canvas(), draw = TRUE) {
  cv <- canvas
  if (is.null(x)) x <- stats::runif(1, cv$usr[1], cv$usr[2])
  if (is.null(y)) y <- stats::runif(1, cv$usr[3], cv$usr[4])
  dir <- stats::runif(1, 0, 2 * pi)
  for (k in seq_len(n)) {
    # Droplets fall off with distance and lean toward the flick direction.
    d <- spread * stats::rexp(1, 2.2)
    a <- dir + stats::rnorm(1, 0, 0.9)
    cx <- x + d * cos(a); cy <- y + d * sin(a)
    r <- max(size * stats::rlnorm(1, 0, 0.7) * exp(-d / spread), 0.8 / cv$res)
    stretch <- 1 + 2.5 * stats::rbeta(1, 1, 4) * (d / spread)
    m <- r * stretch * 1.6
    b <- canvas_block(cv, cx + c(-m, m), cy + c(-m, m))
    if (is.null(b)) next
    u <- (b$X - cx) * cos(a) + (b$Y - cy) * sin(a)
    v <- -(b$X - cx) * sin(a) + (b$Y - cy) * cos(a)
    dist <- sqrt((u / stretch)^2 + v^2)
    dn <- r * (1 + 0.15 * edge_noise(cv, b)) - dist
    cover <- smoothstep(-0.7 / cv$res, 0.7 / cv$res, dn)
    rim <- exp(-pmax(dn, 0) / max(0.25 * r, 1 / cv$res))
    add_pigment(cv, b, density * stats::runif(1, 0.5, 1.2) * (0.55 + 0.9 * rim) * cover,
                col, granulation = 0.3)
  }
  if (draw) paint(cv)
  invisible(cv)
}

#' Drag a brush stroke across the canvas
#'
#' A single stroke along a path. With a wet brush it is a narrow wash; with
#' `dry` near 1 the brush skips over the paper, depositing pigment only on
#' the peaks of the paper's tooth and leaving streaks where hairs ran dry,
#' which is the classic dry-brush texture.
#'
#' @param x,y Path of the stroke in user units.
#' @param col Pigment colour.
#' @param width Brush width in user units.
#' @param dry How dry the brush is, from 0 (wet) to 1 (very dry).
#' @param density Amount of pigment.
#' @param taper Swell and taper the stroke like a brush lifting off. Use
#'   `FALSE` for an even line, as for the lines of a chart.
#' @param canvas,draw As in [wash_polygon()].
#' @return The canvas, invisibly.
#' @examples
#' cv <- paper(c(0, 4), c(0, 2))
#' brush_stroke(c(0.4, 1.8, 3.6), c(0.8, 1.2, 1.0), col = "#5E8A9A", dry = 0.7)
#' graphics::par(cv$oldpar)
#' @export
brush_stroke <- function(x, y, col, width = 0.15, dry = 0.5, density = 0.8,
                         taper = TRUE, canvas = current_canvas(), draw = TRUE) {
  cv <- canvas
  # Resample the path finely so the stroke is smooth.
  s <- c(0, cumsum(sqrt(diff(x)^2 + diff(y)^2)))
  keep <- c(TRUE, diff(s) > 0)                     # drop repeated vertices
  x <- x[keep]; y <- y[keep]; s <- s[keep]
  if (length(s) < 2) return(invisible(cv))
  at <- seq(0, s[length(s)], length.out = max(2, ceiling(s[length(s)] * cv$res / 3)))
  px <- stats::approx(s, x, at)$y; py <- stats::approx(s, y, at)$y
  m <- width * 1.5
  b <- canvas_block(cv, range(px) + c(-m, m), range(py) + c(-m, m))
  if (is.null(b)) return(invisible(cv))

  # Distance to the path and position along it (for pressure and streaks).
  best <- matrix(Inf, nrow(b$X), ncol(b$X))
  along <- across <- matrix(0, nrow(b$X), ncol(b$X))
  xs <- b$X[1, ]; ys <- b$Y[, 1]
  for (i in seq_len(length(px) - 1)) {
    ex <- px[i + 1] - px[i]; ey <- py[i + 1] - py[i]; l2 <- ex^2 + ey^2
    if (l2 == 0) next
    # Only pixels near this segment can be closest to it.
    cj <- which(xs >= min(px[i], px[i + 1]) - m & xs <= max(px[i], px[i + 1]) + m)
    ri <- which(ys >= min(py[i], py[i + 1]) - m & ys <= max(py[i], py[i + 1]) + m)
    if (!length(cj) || !length(ri)) next
    X <- b$X[ri, cj, drop = FALSE]; Y <- b$Y[ri, cj, drop = FALSE]
    t <- pmin(pmax(((X - px[i]) * ex + (Y - py[i]) * ey) / l2, 0), 1)
    dx <- X - px[i] - t * ex; dy <- Y - py[i] - t * ey
    d2 <- dx^2 + dy^2
    bw <- best[ri, cj, drop = FALSE]; closer <- d2 < bw
    bw[closer] <- d2[closer]; best[ri, cj] <- bw
    a <- along[ri, cj, drop = FALSE]
    a[closer] <- (at[i] + t[closer] * sqrt(l2)) / at[length(at)]; along[ri, cj] <- a
    a <- across[ri, cj, drop = FALSE]
    a[closer] <- ((dx * ey - dy * ex) / sqrt(l2))[closer]; across[ri, cj] <- a
  }
  # Pressure: the stroke swells, then lifts off with a tapered tail.
  pressure <- if (taper) sin(pi * pmin(along * 1.15, 1))^0.4 * (1 - 0.3 * along)
              else 1 - 0.15 * along
  half <- 0.5 * width * pmax(pressure, 0.05)
  dn <- half - sqrt(best) + 0.08 * width * edge_noise(cv, b)
  cover <- smoothstep(-0.8 / cv$res, 0.8 / cv$res, dn)
  # Hairs: streak strength varies across the brush, constant along it.
  knots <- stats::runif(25)
  hair <- stats::approx(seq(-1, 1, length.out = 25), knots,
                        pmin(pmax(across / (0.5 * width), -1), 1))$y
  dryness <- dry * (0.4 + 0.8 * along)              # the brush empties as it goes
  catch <- smoothstep(-0.2, 0.6, cv$tooth[b$rows, b$cols] + 3 * (hair - 0.5) -
                        2.2 * (dryness - 0.5))
  rim <- exp(-pmax(dn, 0) / (0.12 * width))
  dens <- density * (1 + 0.5 * rim * (1 - dry)) * ((1 - dry) + dry * catch) * cover
  add_pigment(cv, b, matrix(dens, nrow(b$X)), col, granulation = 0.4)
  if (draw) paint(cv)
  invisible(cv)
}
