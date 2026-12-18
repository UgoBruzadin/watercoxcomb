# Smooth value noise, built from separable interpolation matrices, so a whole
# canvas of noise costs two matrix products instead of a per-pixel loop.

interp_weights <- function(n, cells) {
  t <- seq(0, cells, length.out = n)
  i0 <- pmin(floor(t), cells - 1)
  f <- t - i0
  f <- f * f * (3 - 2 * f)                       # smoothstep, no grid artefacts
  w <- matrix(0, n, cells + 1)
  w[cbind(seq_len(n), i0 + 1)] <- 1 - f
  w[cbind(seq_len(n), i0 + 2)] <- f
  w
}

value_noise <- function(nr, nc, cell_px) {
  cr <- max(1, ceiling(nr / cell_px)); cc <- max(1, ceiling(nc / cell_px))
  m <- matrix(stats::runif((cr + 1) * (cc + 1)), cr + 1, cc + 1)
  interp_weights(nr, cr) %*% m %*% t(interp_weights(nc, cc))
}

# Fractal (multi-octave) noise, standardised to mean 0 and sd 1.
fbm <- function(nr, nc, cell_px, octaves = 4, gain = 0.5) {
  out <- matrix(0, nr, nc); amp <- 1
  for (o in seq_len(octaves)) {
    out <- out + amp * if (cell_px >= 2) value_noise(nr, nc, cell_px)
                       else matrix(stats::runif(nr * nc), nr, nc)
    amp <- amp * gain; cell_px <- cell_px / 2
  }
  (out - mean(out)) / stats::sd(as.vector(out))
}

smoothstep <- function(e0, e1, x) {
  t <- pmin(pmax((x - e0) / (e1 - e0), 0), 1)
  t * t * (3 - 2 * t)
}

srgb_to_lin <- function(c) ifelse(c <= 0.04045, c / 12.92, ((c + 0.055) / 1.055)^2.4)
lin_to_srgb <- function(c) {
  c <- pmin(pmax(c, 0), 1)
  ifelse(c <= 0.0031308, 12.92 * c, 1.055 * c^(1 / 2.4) - 0.055)
}

with_alpha <- function(col, alpha) {
  rgb <- grDevices::col2rgb(col) / 255
  grDevices::rgb(rgb[1, ], rgb[2, ], rgb[3, ], alpha)
}
