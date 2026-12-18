`%||%` <- function(a, b) if (is.null(a)) b else a

#' Watercolor coxcombs in ggplot2
#'
#' Draws an area-true polar area diagram (a coxcomb or rose diagram) in each
#' panel, painted as watercolor on paper with the same engine as
#' [coxcomb_wash()]. Map `x` to the sectors (months, say), `y` to the
#' values, and `fill` to the series.
#'
#' The geom lays out the rose itself, so use it with the default Cartesian
#' coordinates, not [ggplot2::coord_polar()]. A wedge's **area** is
#' proportional to `y`, and the largest value on the y scale fills
#' `radius` of the panel. With fixed scales, roses in different facets are
#' therefore directly comparable, as in Nightingale's two-rose diagram.
#'
#' The painting is rendered as a raster when the plot is drawn, at the
#' device's resolution, so it stays sharp at any size. Rendering takes a
#' second or two per panel. `seed` makes it reproducible, and the user's
#' random-number state is left untouched.
#'
#' @section Aesthetics:
#' `geom_coxcomb_watercolor()` understands these aesthetics (required in
#' bold):
#' * **`x`**: the sector. A discrete `x` keeps every level of its scale, in
#'   order, even if a panel has no data for it.
#' * **`y`**: the value (non-negative).
#' * `fill`: the pigment for each series.
#' * `outline`: `TRUE` for series drawn as an inked outline instead of a
#'   wash, like Nightingale's "all other causes". Rows with a missing
#'   (`NA`) fill are outlined too, which is what
#'   `scale_fill_watercolor(outline = )` uses so the legend shows an
#'   outline as well.
#'
#' Each distinct fill colour is one series; `group` is not used.
#'
#' @inheritParams ggplot2::geom_col
#' @param stat The statistical transformation; the default, `"identity"`,
#'   plots `y` as given.
#' @param glaze If `TRUE`, smaller wedges are glazed over larger ones and the
#'   colours mix like real pigments. If `FALSE` (the default), each larger
#'   wedge is painted only as the ring outside the next smaller one, so the
#'   colours stay clean, as in Nightingale's manuscript.
#' @param labels Whether to letter the sector names around the rim.
#' @param start Angle in radians where the first sector begins: `pi / 2`
#'   is 12 o'clock, `pi` is 9 o'clock.
#' @param clockwise Direction the sectors run in.
#' @param radius Radius of the largest possible wedge, as a fraction of the
#'   panel's shorter side.
#' @param density,granulation Amount of pigment and how much it granulates;
#'   see [wash_polygon()].
#' @param paper If `TRUE`, paint on a textured sheet that fills the panel.
#'   If `FALSE`, paint on a transparent background, so the theme's panel
#'   background shows through.
#' @param paper_col,age Colour and age of the paper; see [paper()].
#' @param ink,family,label_size Colour, font family and size (in mm, as in
#'   [ggplot2::geom_text()]) of the outlines and labels.
#' @param seed Random seed for the painting.
#' @param dpi Rendering resolution. By default it matches the device, with a
#'   minimum of 150 for vector devices such as PDF.
#' @return A ggplot2 layer.
#' @examples
#' library(ggplot2)
#' months <- factor(month.abb, levels = month.abb)
#' df <- data.frame(month = rep(months, 2),
#'                  value = c(5, 9, 14, 20, 12, 6, 4, 7, 11, 16, 10, 5,
#'                            2, 3, 6, 4, 8, 3, 2, 3, 5, 4, 6, 2),
#'                  series = rep(c("a", "b"), each = 12))
#' p <- ggplot(df, aes(month, value, fill = series)) +
#'   geom_coxcomb_watercolor(dpi = 40) +
#'   scale_fill_watercolor() +
#'   theme_watercolor()
#' print(p)
#' @export
geom_coxcomb_watercolor <- function(mapping = NULL, data = NULL, stat = "identity",
                                    position = "identity", ..., glaze = FALSE,
                                    labels = TRUE, start = pi / 2, clockwise = TRUE,
                                    radius = 0.38, density = 0.7, granulation = 0.35,
                                    paper = TRUE,
                                    paper_col = nightingale_palette()[["paper"]],
                                    age = 0.3, ink = "#2B2520", family = "serif",
                                    label_size = 3.2, seed = 1, dpi = NULL,
                                    na.rm = FALSE, show.legend = NA,
                                    inherit.aes = TRUE) {
  ggplot2::layer(
    geom = GeomCoxcombWatercolor, mapping = mapping, data = data, stat = stat,
    position = position, show.legend = show.legend, inherit.aes = inherit.aes,
    params = list(glaze = glaze, labels = labels, start = start,
                  clockwise = clockwise, radius = radius, density = density,
                  granulation = granulation, paper = paper, paper_col = paper_col,
                  age = age, ink = ink, family = family, label_size = label_size,
                  seed = seed, dpi = dpi, na.rm = na.rm, ...)
  )
}

#' @rdname geom_coxcomb_watercolor
#' @format NULL
#' @usage NULL
#' @export
GeomCoxcombWatercolor <- ggplot2::ggproto(
  "GeomCoxcombWatercolor", ggplot2::Geom,
  required_aes = c("x", "y"),
  default_aes = ggplot2::aes(fill = "#8FA3A3", outline = FALSE, colour = NA,
                             alpha = NA),
  draw_key = function(data, params, size) draw_key_wash(data, params, size),

  draw_panel = function(data, panel_params, coord, glaze = FALSE, labels = TRUE,
                        start = pi / 2, clockwise = TRUE, radius = 0.38,
                        density = 0.7, granulation = 0.35, paper = TRUE,
                        paper_col = "#E4D2BD", age = 0.3, ink = "#2B2520",
                        family = "serif", label_size = 3.2, seed = 1, dpi = NULL) {
    if (any(data$y < 0, na.rm = TRUE))
      stop("geom_coxcomb_watercolor() needs non-negative `y`.", call. = FALSE)
    xs <- panel_params$x
    if (xs$is_discrete()) {
      lev <- xs$get_limits()
      idx <- as.integer(round(data$x)); n <- length(lev); sector_labels <- lev
    } else {
      u <- sort(unique(data$x))
      idx <- match(data$x, u); n <- length(u); sector_labels <- format(u)
    }
    # A series is a pigment: one fill colour (or one inked outline). This
    # ignores `group`, which by default also splits by the sector variable.
    ink_rows <- is.na(data$fill) | as.logical(data$outline)
    series <- ifelse(ink_rows, paste0("ink:", data$fill), as.character(data$fill))
    keys <- unique(series)
    values <- matrix(0, n, length(keys), dimnames = list(NULL, keys))
    for (k in seq_len(nrow(data)))
      values[idx[k], series[k]] <- values[idx[k], series[k]] + max(data$y[k], 0, na.rm = TRUE)
    cols <- data$fill[match(keys, series)]; names(cols) <- keys
    outline <- keys[ink_rows[match(keys, series)]]
    ref <- max(abs(panel_params$y$limits %||% panel_params$y.range), na.rm = TRUE)

    grid::gTree(
      values = values, cols = cols, outline = outline, ref = ref,
      labels = if (isTRUE(labels)) sector_labels else NULL,
      glaze = glaze, start = start, clockwise = clockwise, radius = radius,
      density = density, granulation = granulation, paper = paper,
      paper_col = paper_col, age = age, ink = ink, family = family,
      label_size = label_size, seed = seed, dpi = dpi,
      cl = "watercoxcomb_grob"
    )
  }
)

device_dpi <- function() {
  d <- grDevices::dev.size("px")[1] / grDevices::dev.size("in")[1]
  if (!is.finite(d) || d < 150) 150 else d
}

#' @importFrom grid makeContent
#' @export
makeContent.watercoxcomb_grob <- function(x) {
  w <- grid::convertWidth(grid::unit(1, "npc"), "inches", valueOnly = TRUE)
  h <- grid::convertHeight(grid::unit(1, "npc"), "inches", valueOnly = TRUE)
  if (w <= 0 || h <= 0 || x$ref <= 0) return(x)
  dpi <- x$dpi %||% device_dpi()
  dpi <- min(dpi, sqrt(6e6 / (w * h)))       # keep the raster to ~6 megapixels

  kids <- with_seed(x$seed, {
    cv <- if (isTRUE(x$paper)) new_canvas(c(0, w, 0, h), dpi, x$paper_col, x$age)
          else new_canvas(c(0, w, 0, h), dpi, "#FFFFFF", age = 0, grain = 0,
                          edges = FALSE)
    lay <- coxcomb_layout(x$values, w / 2, h / 2,
                          scale = x$radius * min(w, h) / sqrt(x$ref),
                          start = x$start, clockwise = x$clockwise, glaze = x$glaze,
                          outline = x$outline, labels = x$labels, label_min = 0.6)
    for (wsh in lay$washes)
      wash_polygon(wsh$x, wsh$y, col = x$cols[[wsh$series]], density = x$density,
                   granulation = x$granulation, canvas = cv, draw = FALSE)
    out <- list(grid::rasterGrob(canvas_raster(cv, transparent = !isTRUE(x$paper)),
                                 x = 0, y = 0, width = grid::unit(1, "npc"),
                                 height = grid::unit(1, "npc"), just = c(0, 0),
                                 interpolate = FALSE))
    wob <- lay$rmax * 0.004
    for (o in lay$outlines) {
      out[[length(out) + 1]] <- grid::polygonGrob(
        o$x, o$y, default.units = "inches",
        gp = grid::gpar(fill = with_alpha(x$ink, 0.07), col = NA))
      for (pass in 1:2)
        out[[length(out) + 1]] <- grid::polygonGrob(
          o$x + stats::rnorm(length(o$x), 0, wob), o$y + stats::rnorm(length(o$y), 0, wob),
          default.units = "inches",
          gp = grid::gpar(fill = NA, col = with_alpha(x$ink, 0.75), lwd = 1.4))
    }
    if (!is.null(lay$labels)) {
      l <- lay$labels
      for (i in seq_len(nrow(l)))
        out[[length(out) + 1]] <- grid::textGrob(
          l$label[i], l$x[i], l$y[i], default.units = "inches", rot = l$angle[i],
          gp = grid::gpar(col = x$ink, fontfamily = x$family, fontface = "italic",
                          fontsize = x$label_size * ggplot2::.pt))
    }
    out
  })
  grid::setChildren(x, do.call(grid::gList, kids))
}

#' Legend key: a small wash
#'
#' A swatch with a darker dried edge for washed series, or an inked outline
#' for series drawn with `outline = TRUE`.
#'
#' @param data,params,size Supplied by ggplot2.
#' @return A grob.
#' @export
draw_key_wash <- function(data, params, size) {
  ink <- params$ink %||% "#2B2520"
  if (is.na(data$fill) || isTRUE(as.logical(data$outline))) {
    return(grid::rectGrob(width = grid::unit(0.8, "npc"), height = grid::unit(0.8, "npc"),
                          gp = grid::gpar(fill = with_alpha(ink, 0.07),
                                          col = with_alpha(ink, 0.8), lwd = 1.2)))
  }
  fill <- data$fill %||% "#8FA3A3"
  edge <- grDevices::adjustcolor(fill, red.f = 0.75, green.f = 0.75, blue.f = 0.75)
  grid::rectGrob(width = grid::unit(0.8, "npc"), height = grid::unit(0.8, "npc"),
                 gp = grid::gpar(fill = with_alpha(fill, 0.85), col = edge, lwd = 1))
}

#' Watercolor fill scale
#'
#' A discrete fill scale using [watercolor_pal()]: muted, pigment-like
#' colours led by Nightingale's blue-grey and salmon.
#'
#' @param ... Passed to [ggplot2::discrete_scale()], for example `name`.
#' @param outline Levels to draw as inked outlines instead of washes, like
#'   Nightingale's "all other causes". They also get an outlined legend key.
#' @return A ggplot2 scale.
#' @examples
#' scale_fill_watercolor(outline = "Other")
#' @export
scale_fill_watercolor <- function(..., outline = NULL) {
  sc <- ggplot2::discrete_scale(aesthetics = "fill", palette = watercolor_pal(),
                                na.translate = TRUE, ...)
  if (is.null(outline)) return(sc)
  ggplot2::ggproto(NULL, sc, map = function(self, x, limits = self$get_limits()) {
    washed <- setdiff(limits, outline)
    pal <- stats::setNames(watercolor_pal()(length(washed)), washed)
    unname(pal[as.character(x)])          # outline levels come out as NA
  })
}

#' A paper-coloured ggplot2 theme
#'
#' A void theme on a paper-coloured background with italic serif lettering,
#' to go with [geom_coxcomb_watercolor()].
#'
#' @param paper_col Background colour; match it to the geom's `paper_col`.
#' @param base_family,base_size Font family and size.
#' @param ink Text colour.
#' @return A ggplot2 theme.
#' @export
theme_watercolor <- function(paper_col = nightingale_palette()[["paper"]],
                             base_family = "serif", base_size = 12,
                             ink = "#2B2520") {
  ggplot2::theme_void(base_size = base_size, base_family = base_family) +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = paper_col, colour = NA),
      text = ggplot2::element_text(colour = ink, face = "italic"),
      plot.title = ggplot2::element_text(hjust = 0.5, size = ggplot2::rel(1.5),
                                         margin = ggplot2::margin(b = 8)),
      strip.text = ggplot2::element_text(margin = ggplot2::margin(b = 4)),
      legend.position = "bottom",
      plot.margin = ggplot2::margin(14, 14, 14, 14)
    )
}
