# A canvas is a pixel grid laid over the plot region. Pigment is accumulated
# as a density per pigment and per pixel, and composited over the paper with
# Kubelka-Munk theory, which is how real glazes combine: each layer absorbs
# light, instead of being alpha-blended on top.

.wc <- new.env(parent = emptyenv())

current_canvas <- function() {
  if (is.null(.wc$canvas)) stop("No canvas: call paper() first.", call. = FALSE)
  .wc$canvas
}

canvas_block <- function(cv, xr, yr) {
  cols <- which(cv$px >= xr[1] & cv$px <= xr[2])
  rows <- which(cv$py >= yr[1] & cv$py <= yr[2])
  if (!length(cols) || !length(rows)) return(NULL)
  list(rows = rows, cols = cols,
       X = matrix(cv$px[cols], length(rows), length(cols), byrow = TRUE),
       Y = matrix(cv$py[rows], length(rows), length(cols)))
}

# Kubelka-Munk ratio K/S for a reflectance in linear light.
ks_of <- function(r) { r <- pmin(pmax(r, 0.004), 0.996); (1 - r)^2 / (2 * r) }

add_pigment <- function(cv, b, dens, col, granulation) {
  key <- grDevices::rgb(t(grDevices::col2rgb(col)), maxColorValue = 255)
  p <- cv$pigments[[key]]
  if (is.null(p)) {
    p <- list(ks = ks_of(srgb_to_lin(grDevices::col2rgb(col)[, 1] / 255)),
              gran = granulation, dens = matrix(0, cv$nr, cv$nc))
  }
  p$dens[b$rows, b$cols] <- p$dens[b$rows, b$cols] + pmax(dens, 0)
  cv$pigments[[key]] <- p
  cv$dirty <- rbind(cv$dirty, c(range(b$rows), range(b$cols)))
  invisible(NULL)
}

composite <- function(cv, rows, cols) {
  tooth <- cv$tooth[rows, cols]; floc <- cv$floc[rows, cols]
  dens <- lapply(as.list(cv$pigments), function(p) {
    d <- p$dens[rows, cols]
    # Granulation: pigment settles into the hollows of the paper (low tooth)
    # and clumps (flocculates) into a fine mottle.
    if (p$gran > 0) d <- d * pmax(0, 1 - p$gran * (0.45 * tooth - 0.3 * floc))
    list(d = d, ks = p$ks)
  })
  out <- array(0, c(length(rows), length(cols), 3))
  for (ch in 1:3) {
    ks <- ks_of(cv$paper[rows, cols, ch])
    for (p in dens) ks <- ks + p$d * p$ks[ch]
    out[, , ch] <- lin_to_srgb(1 + ks - sqrt(ks^2 + 2 * ks))
  }
  out
}

#' Draw a canvas, or part of it, onto the current device
#'
#' Washes are painted into the canvas and only appear when it is drawn.
#' [coxcomb_wash()] and the stain functions draw for you, but after calling
#' [wash_polygon()] with `draw = FALSE` call `paint()` yourself.
#'
#' @param canvas A canvas from [paper()]; defaults to the current one.
#' @param all Redraw the whole canvas instead of only what changed.
#' @return The canvas, invisibly.
#' @export
paint <- function(canvas = current_canvas(), all = FALSE) {
  cv <- canvas
  if (all) {
    rr <- c(1, cv$nr); cc <- c(1, cv$nc)
  } else {
    if (is.null(cv$dirty)) return(invisible(cv))
    rr <- range(cv$dirty[, 1:2]); cc <- range(cv$dirty[, 3:4])
  }
  rows <- rr[1]:rr[2]; cols <- cc[1]:cc[2]
  graphics::rasterImage(canvas_raster(cv, rows, cols),
                        cv$usr[1] + (cc[1] - 1) / cv$res, cv$usr[4] - rr[2] / cv$res,
                        cv$usr[1] + cc[2] / cv$res, cv$usr[4] - (rr[1] - 1) / cv$res,
                        interpolate = FALSE)
  cv$dirty <- NULL
  invisible(cv)
}

canvas_raster <- function(cv, rows = seq_len(cv$nr), cols = seq_len(cv$nc),
                          transparent = FALSE) {
  img <- composite(cv, rows, cols)
  if (transparent) {
    # Painted over white: recover a colour and opacity that look the same
    # over white, and let any other background show through the paper.
    a <- 1 - pmin(img[, , 1], img[, , 2], img[, , 3])
    un <- function(c) pmin(pmax((c - (1 - a)) / pmax(a, 1e-6), 0), 1)
    ras <- grDevices::rgb(un(img[, , 1]), un(img[, , 2]), un(img[, , 3]), pmin(pmax(a, 0), 1))
  } else {
    ras <- grDevices::rgb(img[, , 1], img[, , 2], img[, , 3])
  }
  dim(ras) <- dim(img)[1:2]
  grDevices::as.raster(ras)
}

# Signed distance from every pixel of a block to a polygon (positive inside).
sdf_polygon <- function(X, Y, x, y) {
  n <- length(x)
  dmin <- matrix(Inf, nrow(X), ncol(X)); inside <- matrix(FALSE, nrow(X), ncol(X))
  j <- n
  for (i in seq_len(n)) {
    ax <- x[j]; ay <- y[j]; ex <- x[i] - ax; ey <- y[i] - ay
    l2 <- ex^2 + ey^2
    t <- if (l2 > 0) pmin(pmax(((X - ax) * ex + (Y - ay) * ey) / l2, 0), 1) else 0
    dmin <- pmin(dmin, (X - ax - t * ex)^2 + (Y - ay - t * ey)^2)
    inside <- xor(inside, ((ay > Y) != (y[i] > Y)) & (X < ex * (Y - ay) / ey + ax))
    j <- i
  }
  ifelse(inside, 1, -1) * sqrt(dmin)
}

# Drop vertices closer than `tol` to the last one kept: dense outlines (a
# violin has ~1000 vertices) cost far more than they show at pixel scale.
thin_polygon <- function(x, y, tol) {
  if (length(x) < 60) return(list(x = x, y = y))
  keep <- logical(length(x)); keep[1] <- TRUE
  lx <- x[1]; ly <- y[1]; tol2 <- tol^2
  for (i in 2:length(x)) {
    if ((x[i] - lx)^2 + (y[i] - ly)^2 >= tol2) { keep[i] <- TRUE; lx <- x[i]; ly <- y[i] }
  }
  list(x = x[keep], y = y[keep])
}

polygon_area <- function(x, y) abs(sum(x * c(y[-1], y[1]) - c(x[-1], x[1]) * y)) / 2

# A fresh random mix of the canvas's two edge-noise fields.
edge_noise <- function(cv, b) {
  phi <- stats::runif(1, 0, 2 * pi)
  cos(phi) * cv$edge1[b$rows, b$cols] + sin(phi) * cv$edge2[b$rows, b$cols]
}

#' Paint a polygon as a watercolor wash
#'
#' Adds one wash of pigment to the canvas started by [paper()]. The wash
#' has the main features of real watercolor (Curtis et al., 1997):
#'
#' * a ragged edge where the wet front stopped against the paper fibres;
#' * **edge darkening**, where pigment is carried to the rim as the wash dries;
#' * an uneven body, where pigment pooled while it was wet;
#' * **backruns** ("cauliflowers"), where water crept back into a drying
#'   wash and pushed the pigment out into a frilly rim;
#' * **granulation**, where pigment settles into the hollows of the paper;
#' * **glazing**: overlapping washes combine by Kubelka-Munk mixing, as
#'   layers of real pigment do, instead of by alpha blending.
#'
#' @param x,y Polygon vertices in user units.
#' @param col Pigment colour, as it looks painted at full strength on white.
#' @param density Amount of pigment; `1` gives roughly `col`.
#' @param edge Strength of edge darkening.
#' @param roughness Raggedness of the edge.
#' @param blooms Number of backruns; `NA` picks 0 to 2 at random.
#' @param granulation How strongly the pigment settles into the paper grain,
#'   from 0 to 1.
#' @param canvas A canvas from [paper()]; defaults to the current one.
#' @param draw Draw the result now. Use `FALSE` when painting many washes and
#'   call [paint()] once at the end.
#' @return The canvas, invisibly.
#' @references Curtis, C. J., Anderson, S. E., Seims, J. E., Fleischer, K. W.
#'   and Salesin, D. H. (1997). Computer-generated watercolor. *SIGGRAPH '97*.
#' @examples
#' cv <- paper(c(-1.5, 1.5), c(-1.5, 1.5))
#' a <- seq(0, 2 * pi, length.out = 60)
#' wash_polygon(cos(a), sin(a), col = "#5E8A9A", blooms = 1)
#' graphics::par(cv$oldpar)
#' @export
wash_polygon <- function(x, y, col, density = 0.8, edge = 0.9, roughness = 1,
                         blooms = NA, granulation = 0.35,
                         canvas = current_canvas(), draw = TRUE) {
  cv <- canvas
  th <- thin_polygon(x, y, 1 / cv$res); x <- th$x; y <- th$y
  size <- sqrt(polygon_area(x, y))
  if (size <= 0) return(invisible(cv))
  amp <- roughness * (0.003 * size + 0.8 / cv$res)
  m <- 5 * amp + 2 / cv$res
  b <- canvas_block(cv, range(x) + c(-m, m), range(y) + c(-m, m))
  if (is.null(b)) return(invisible(cv))

  # A slight outward bleed (`amp`) lets neighbouring washes meet in a thin,
  # darker seam instead of leaving slivers of bare paper between them.
  dn <- sdf_polygon(b$X, b$Y, x, y) + amp * (1 + edge_noise(cv, b))
  cover <- smoothstep(-0.8 / cv$res, 0.8 / cv$res, dn)
  w <- max(0.035 * size, 2.5 / cv$res)
  rim <- exp(-pmax(dn, 0) / w)
  phi <- stats::runif(1, 0, 2 * pi)
  body <- cos(phi) * cv$body1[b$rows, b$cols] + sin(phi) * cv$body2[b$rows, b$cols]
  dens <- density * (1 + 0.22 * body) * (1 + edge * rim)

  if (is.na(blooms)) blooms <- if (size * cv$res > 60) stats::rbinom(1, 2, 0.35) else 0
  for (k in seq_len(blooms)) {
    ok <- which(dn > 0.3 * size)
    if (!length(ok)) break
    c0 <- ok[sample.int(length(ok), 1)]
    rb <- stats::runif(1, 0.15, 0.32) * size
    db <- rb * (1 + 0.45 * edge_noise(cv, b)) -
      sqrt((b$X - b$X[c0])^2 + (b$Y - b$Y[c0])^2)
    wb <- w * 0.8
    dens <- dens * (1 - 0.5 * smoothstep(-wb, wb, db)) +
      density * 0.9 * exp(-abs(db) / wb)
  }
  add_pigment(cv, b, dens * cover, col, granulation)
  if (draw) paint(cv)
  invisible(cv)
}
