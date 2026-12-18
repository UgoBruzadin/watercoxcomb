blur <- function(m, k = 5) {
  f <- rep(1 / k, k)
  m <- t(apply(m, 1, function(r) as.numeric(stats::filter(r, f, circular = TRUE))))
  apply(m, 2, function(cl) as.numeric(stats::filter(cl, f, circular = TRUE)))
}

rescale01 <- function(m) (m - min(m)) / (max(m) - min(m))

#' Start a new plot on aged paper
#'
#' Opens a blank base-graphics plot with an aged-paper background: a mottled
#' low-frequency stain, fine grain, and darker edges.
#'
#' @param xlim,ylim Plot limits in user units.
#' @param col Paper colour.
#' @param stain Strength of the mottled staining, from 0 to 1.
#' @param grain Strength of the fine paper grain, from 0 to 1.
#' @param vignette Strength of the darkening toward the edges, from 0 to 1.
#' @return The plot's user coordinates (`par("usr")`), invisibly.
#' @examples
#' paper(c(0, 10), c(0, 7))
#' @export
paper <- function(xlim, ylim, col = nightingale_palette()[["paper"]],
                  stain = 0.5, grain = 0.5, vignette = 0.5) {
  op <- graphics::par(mar = c(0, 0, 0, 0), bg = col, xaxs = "i", yaxs = "i")
  graphics::plot.new()
  graphics::plot.window(xlim, ylim, asp = 1)
  usr <- graphics::par("usr")
  brown <- "#6B4A2B"

  # Low-frequency mottling: blurred noise, so the paper looks unevenly aged.
  nr <- 70; nc <- 100
  m <- rescale01(blur(blur(matrix(stats::rnorm(nr * nc), nr, nc), 9), 9))
  graphics::rasterImage(matrix(with_alpha(brown, stain * 0.16 * m^2), nr, nc),
                        usr[1], usr[3], usr[2], usr[4], interpolate = TRUE)

  # Fine grain.
  nr <- 350; nc <- 500
  g <- matrix(stats::runif(nr * nc), nr, nc)
  graphics::rasterImage(matrix(with_alpha(brown, grain * 0.06 * g), nr, nc),
                        usr[1], usr[3], usr[2], usr[4], interpolate = FALSE)

  # Darker, foxed edges.
  nr <- 120; nc <- 170
  yy <- matrix(seq(-1, 1, length.out = nr), nr, nc)
  xx <- matrix(seq(-1, 1, length.out = nc), nr, nc, byrow = TRUE)
  d <- pmax(abs(xx), abs(yy))^6
  graphics::rasterImage(matrix(with_alpha(brown, vignette * 0.35 * d), nr, nc),
                        usr[1], usr[3], usr[2], usr[4], interpolate = TRUE)

  graphics::par(op[c("xaxs", "yaxs")])
  invisible(usr)
}
