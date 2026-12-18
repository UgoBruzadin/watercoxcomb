box_blur <- function(m, k = 3) {
  f <- rep(1 / k, k)
  m <- t(apply(m, 1, function(r) as.numeric(stats::filter(r, f, circular = TRUE))))
  apply(m, 2, function(cl) as.numeric(stats::filter(cl, f, circular = TRUE)))
}

# Cellulose fibres: short, gently curving threads, some lighter and some
# darker than the sheet, accumulated into a pixel field.
fiber_field <- function(nr, nc, n, len = 28) {
  x <- stats::runif(n, 1, nc); y <- stats::runif(n, 1, nr)
  ang <- stats::runif(n, 0, 2 * pi); bend <- stats::rnorm(n, 0, 0.06)
  keep <- sample(6:len, n, replace = TRUE)
  val <- sample(c(-1, 1, 1), n, replace = TRUE) * stats::runif(n, 0.4, 1)
  idx <- vals <- vector("list", len)
  for (s in seq_len(len)) {
    ang <- ang + bend + stats::rnorm(n, 0, 0.05)
    x <- x + 0.8 * cos(ang); y <- y + 0.8 * sin(ang)
    ok <- s <= keep & x >= 1 & x <= nc & y >= 1 & y <= nr
    idx[[s]] <- (round(x[ok]) - 1) * nr + round(y[ok]); vals[[s]] <- val[ok]
  }
  agg <- rowsum(unlist(vals), unlist(idx))
  f <- matrix(0, nr, nc); f[as.integer(rownames(agg))] <- agg
  box_blur(f, 2)
}

# Soft circular marks with an irregular outline, accumulated into `field`.
spots <- function(field, n, rmin, rmax, edge_bias = 0, ring = FALSE) {
  nr <- nrow(field); nc <- ncol(field)
  rmax <- max(rmax, rmin * 1.5)               # low-resolution canvases
  for (k in seq_len(n)) {
    cx <- stats::runif(1, 1, nc); cy <- stats::runif(1, 1, nr)
    if (stats::runif(1) < edge_bias) {        # foxing gathers near the edges
      u <- stats::rbeta(1, 1, 6); if (stats::runif(1) < 0.5) u <- 1 - u
      if (stats::runif(1) < 0.5) cx <- 1 + u * (nc - 1) else cy <- 1 + u * (nr - 1)
    }
    r <- exp(stats::runif(1, log(rmin), log(rmax)))
    m <- ceiling(r * 1.8)
    rows <- max(1, floor(cy - m)):min(nr, ceiling(cy + m))
    cols <- max(1, floor(cx - m)):min(nc, ceiling(cx + m))
    if (length(rows) < 2 || length(cols) < 2) next
    d <- sqrt(outer((rows - cy)^2, (cols - cx)^2, "+"))
    a <- atan2(outer(rows - cy, rep(1, length(cols))), outer(rep(1, length(rows)), cols - cx))
    wob <- r * (1 + 0.18 * sin(3 * a + stats::runif(1, 0, 6)) + 0.1 * sin(7 * a + stats::runif(1, 0, 6)))
    v <- if (ring) exp(-((d - wob) / (0.06 * r + 1))^2) + 0.12 * (d < wob)
         else (1 - smoothstep(0.3 * wob, wob, d)) * stats::runif(1, 0.4, 1)
    field[rows, cols] <- field[rows, cols] + v
  }
  field
}

# Build a canvas (paper plus empty pigment layers) over the rectangle `usr`
# (xmin, xmax, ymin, ymax) at `res` pixels per unit. Device-independent, so
# both base graphics (paper()) and grid (the ggplot2 geom) can use it.
new_canvas <- function(usr, res, col, age = 0.5, grain = 0.6, edges = TRUE) {
  cv <- new.env(parent = emptyenv())
  cv$usr <- usr; cv$res <- res
  cv$nc <- nc <- max(2, round((usr[2] - usr[1]) * res))
  cv$nr <- nr <- max(2, round((usr[4] - usr[3]) * res))
  cv$px <- usr[1] + (seq_len(nc) - 0.5) / res
  cv$py <- usr[4] - (seq_len(nr) - 0.5) / res
  cv$pigments <- new.env(parent = emptyenv())

  # Shared noise fields for every wash on this sheet.
  cv$edge1 <- fbm(nr, nc, 0.35 * res, 5); cv$edge2 <- fbm(nr, nc, 0.35 * res, 5)
  cv$body1 <- fbm(nr, nc, 1.2 * res, 3);  cv$body2 <- fbm(nr, nc, 1.2 * res, 3)
  cv$floc  <- fbm(nr, nc, 5, 2)

  # Cold-press tooth: ridged noise gives rounded bumps separated by hollows.
  t1 <- fbm(nr, nc, 9, 3)
  tooth <- 1 - abs(t1); tooth <- (tooth - mean(tooth)) / stats::sd(as.vector(tooth))
  cv$tooth <- tooth
  sh <- tooth - tooth[c(3:nr, nr, nr), c(3:nc, nc, nc)]   # light from top left
  shade <- 1 + grain * 0.035 * sh / stats::sd(as.vector(sh))
  fib <- fiber_field(nr, nc, max(1, round(nr * nc / 350)))
  shade <- shade * (1 + grain * 0.05 * pmax(pmin(fib, 2), -2))

  # Ageing: blotchy yellowing, darker toward a noisy edge, foxing, tide marks.
  blotch <- smoothstep(-0.3, 2.2, fbm(nr, nc, 2.5 * res, 4))
  a <- 0.10 * blotch
  if (edges) {
    yy <- matrix(seq(-1, 1, length.out = nr), nr, nc)
    xx <- matrix(seq(-1, 1, length.out = nc), nr, nc, byrow = TRUE)
    edgy <- pmax(abs(xx), abs(yy)) + 0.05 * fbm(nr, nc, 0.6 * res, 3)
    a <- a + 0.45 * smoothstep(0.75, 1.02, edgy)
  }
  fox <- spots(matrix(0, nr, nc), round(60 * age), 1.5, 0.04 * res,
               edge_bias = if (edges) 0.6 else 0)
  fox <- spots(fox, round(4 * age), 0.15 * res, 0.5 * res)
  tide <- spots(matrix(0, nr, nc), stats::rpois(1, 2 * age) + 1, 0.4 * res, 1.6 * res,
                ring = TRUE)
  a <- pmin(age * (a + 0.35 * pmin(fox, 1.2) + 0.10 * pmin(tide, 1.5)), 0.85)

  base <- srgb_to_lin(grDevices::col2rgb(col)[, 1] / 255)
  brown <- c(0.80, 0.60, 0.38)               # what ageing lets through per channel
  cv$paper <- array(0, c(nr, nc, 3))
  for (ch in 1:3) cv$paper[, , ch] <- base[ch] * (1 - a * (1 - brown[ch])) * shade
  cv
}

# Run `code` with a fixed seed, then put the user's random-number state back.
with_seed <- function(seed, code) {
  if (is.null(seed)) return(code)
  genv <- globalenv()
  old <- if (exists(".Random.seed", genv, inherits = FALSE)) get(".Random.seed", genv)
  on.exit(if (is.null(old)) rm(".Random.seed", envir = genv)
          else assign(".Random.seed", old, envir = genv))
  set.seed(seed)
  code
}

#' Start a new plot on watercolor paper
#'
#' Opens a blank base-graphics plot and lays a paint canvas over it: a sheet
#' of cold-press paper with a bumpy tooth lit from the top left, visible
#' cellulose fibres, uneven yellowing toward the edges, foxing spots, and old
#' tide marks. Pigment painted later with [wash_polygon()],
#' [coxcomb_wash()] or the stain functions settles into this paper's grain.
#'
#' Like [graphics::plot.new()], `paper()` starts a new plot, and it sets
#' zero margins so the sheet fills the device. Those settings must stay in
#' place while you paint on it. The previous settings are kept in the
#' canvas as `oldpar`, so you can restore them when you are done with
#' `par(canvas$oldpar)`.
#'
#' For ggplot2, use [geom_coxcomb_watercolor()] instead.
#'
#' @param xlim,ylim Plot limits in user units.
#' @param col Colour of the sheet.
#' @param age How yellowed, foxed and stained the sheet is, from 0 to 1.
#' @param grain Strength of the paper tooth and fibres, from 0 to 1.
#' @param res Canvas resolution in pixels per user unit. By default it
#'   matches the device.
#' @param seed Optional random seed for the paper. The random-number state
#'   is restored afterwards.
#' @return The canvas, invisibly. It also becomes the current canvas.
#' @examples
#' cv <- paper(c(0, 10), c(0, 7))
#' graphics::par(cv$oldpar)
#' @export
paper <- function(xlim, ylim, col = nightingale_palette()[["paper"]],
                  age = 0.5, grain = 0.6, res = NULL, seed = NULL) {
  oldpar <- graphics::par(mar = c(0, 0, 0, 0), xaxs = "i", yaxs = "i")
  graphics::plot.new()
  graphics::plot.window(xlim, ylim, asp = 1)
  usr <- graphics::par("usr")
  if (is.null(res)) res <- grDevices::dev.size("px")[1] / (usr[2] - usr[1])
  res <- min(res, 2400 / (usr[2] - usr[1]))
  cv <- with_seed(seed, new_canvas(usr, res, col, age, grain))
  cv$oldpar <- oldpar
  .wc$canvas <- cv
  paint(cv, all = TRUE)
  invisible(cv)
}
