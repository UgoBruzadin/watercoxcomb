# Repaint any ggplot in watercolor.
#
# At draw time the plot is drawn once with every geom primitive (rect,
# polygon, path, points, lines, segments) swapped for a recorder that notes
# where it lands on the device. Those shapes are then painted onto one sheet
# of paper, the sheet is drawn, and the plot is drawn again on top with the
# geoms removed, so axes, text and legends stay as crisp ink.

#' Paint any ggplot in watercolor
#'
#' Turns an ordinary ggplot into a painting on watercolor paper:
#'
#' * bars, tiles, areas, ribbons, violins, polygons and maps become **washes**;
#' * lines, paths and segments become **brush strokes**;
#' * points become **drops**.
#'
#' The washes are painted on one sheet, in the order the layers are drawn,
#' so where they overlap they glaze as real pigment does (Kubelka-Munk
#' mixing). Legend keys are painted too. Axes, text and guides stay as ink.
#' The painting is redone at the device's resolution whenever the plot is
#' drawn, with a fixed `seed`, so it looks the same every time.
#'
#' @param plot A ggplot.
#' @param theme A theme added to the plot first, or `NULL` to keep the plot's
#'   own. The default, [theme_paper()], clears the backgrounds so the paper
#'   shows through.
#' @param paper_col Colour of the sheet.
#' @param age,grain Ageing and texture of the paper; see [paper()].
#' @param density Amount of pigment.
#' @param granulation How much pigment settles into the paper grain.
#' @param roughness Raggedness of wash edges; see [wash_polygon()].
#' @param dry How dry the brush is for lines, from 0 to 1.
#' @param seed Random seed for the paint. The random-number state is restored.
#' @param dpi Painting resolution; by default that of the device.
#' @return A grob of class `watercolor_plot`. Print it, `grid::grid.draw()` it,
#'   or save it with [ggplot2::ggsave()].
#' @examples
#' library(ggplot2)
#' p <- ggplot(mtcars, aes(factor(cyl), fill = factor(gear))) +
#'   geom_bar() + scale_fill_watercolor()
#' watercolor(p)
#' @export
watercolor <- function(plot, theme = theme_paper(),
                       paper_col = nightingale_palette()[["paper"]], age = 0.3,
                       grain = 0.6, density = 0.75, granulation = 0.35, roughness = 0.5,
                       dry = 0.15, seed = 1, dpi = NULL) {
  if (!is.null(theme)) plot <- plot + theme
  gt <- ggplot2::ggplotGrob(plot)
  grid::gTree(record = wrap_geoms(gt, "record"), visible = wrap_geoms(gt, "hide"),
              paper_col = paper_col, age = age, grain = grain, density = density,
              granulation = granulation, roughness = roughness, dry = dry,
              seed = seed, dpi = dpi,
              cl = "watercolor_plot")
}

#' @export
print.watercolor_plot <- function(x, newpage = TRUE, ...) {
  if (newpage) grid::grid.newpage()
  grid::grid.draw(x)
  invisible(x)
}

#' @export
plot.watercolor_plot <- function(x, ...) print(x, ...)

prim_classes <- c("rect", "polygon", "pathgrob", "points", "polyline", "lines",
                  "segments")

# Walk a ggplot gtable. Inside panels and legend keys, replace each geom
# primitive with a recorder ("record") or with nothing ("hide"). Theme
# furniture (panel grid and background, legend key backgrounds) is left alone.
wrap_geoms <- function(x, mode, active = FALSE) {
  if (inherits(x, "gtable")) {
    nm <- x$layout$name
    for (i in seq_along(x$grobs)) {
      act <- active || grepl("^panel", nm[i]) || grepl("^key-", nm[i])
      x$grobs[[i]] <- wrap_geoms(x$grobs[[i]], mode, act)
    }
    return(x)
  }
  if (inherits(x, "gTree")) {
    if (grepl("^(grill|panel\\.|legend\\.|axis|strip|guide\\.)", x$name %||% "")) return(x)
    for (i in seq_along(x$children)) {
      ch <- x$children[[i]]
      x$children[[i]] <- wrap_geoms(ch, mode, active)
    }
    return(x)
  }
  if (!active || !inherits(x, prim_classes) ||
      grepl("^(panel\\.|legend\\.)", x$name %||% "")) return(x)
  if (mode == "hide") return(grid::nullGrob(name = x$name))
  grid::grob(prim = x, vp = x$vp, name = x$name, cl = "wc_record")
}

#' @importFrom grid drawDetails
#' @export
drawDetails.wc_record <- function(x, recording) {
  s <- record_shapes(x$prim)
  if (length(s)) .wc$shapes <- c(.wc$shapes, s)
}

#' @export
drawDetails.watercolor_plot <- function(x, recording) {
  w <- grid::convertWidth(grid::unit(1, "npc"), "inches", valueOnly = TRUE)
  h <- grid::convertHeight(grid::unit(1, "npc"), "inches", valueOnly = TRUE)
  o <- grid::deviceLoc(grid::unit(0, "npc"), grid::unit(0, "npc"), valueOnly = TRUE)
  .wc$origin <- c(o$x, o$y)
  .wc$shapes <- list()
  on.exit(.wc$shapes <- NULL)

  grid::grid.draw(x$record, recording = FALSE)      # pass 1: find the shapes
  shapes <- .wc$shapes
  dpi <- x$dpi %||% device_dpi()
  dpi <- min(dpi, sqrt(6e6 / (w * h)))
  ras <- with_seed(x$seed, {
    cv <- new_canvas(c(0, w, 0, h), dpi, x$paper_col, x$age, x$grain)
    for (s in shapes) paint_shape(cv, s, x)
    canvas_raster(cv)
  })
  grid::grid.draw(grid::rasterGrob(ras, width = grid::unit(1, "npc"),
                                   height = grid::unit(1, "npc"), interpolate = TRUE),
                  recording = FALSE)
  grid::grid.draw(x$visible, recording = FALSE)    # pass 2: the ink
}

paint_shape <- function(cv, s, x) {
  if (s$type == "poly") {
    wash_polygon(s$x, s$y, s$col, density = x$density * s$alpha,
                 roughness = x$roughness, granulation = x$granulation,
                 canvas = cv, draw = FALSE)
  } else if (s$type == "line") {
    brush_stroke(s$x, s$y, s$col, width = max(s$lwd / 96 * 1.25, 1.5 / cv$res),
                 dry = x$dry, density = x$density * 1.5 * s$alpha, taper = FALSE,
                 canvas = cv, draw = FALSE)
  } else if (s$type == "drop") {
    a <- seq(0, 2 * pi, length.out = 25)[-25]
    wash_polygon(s$x + s$r * cos(a), s$y + s$r * sin(a), s$col,
                 density = x$density * 1.1 * s$alpha, edge = 1.2, blooms = 0,
                 granulation = x$granulation, canvas = cv, draw = FALSE)
  }
}

# ---- turning grid primitives into shapes in device inches -------------------

gp_value <- function(g, name) {
  v <- g$gp[[name]]
  if (is.null(v)) v <- grid::get.gpar(name)[[1]]
  v
}

dev_xy <- function(x, y) {
  d <- grid::deviceLoc(x, y, valueOnly = TRUE)
  list(x = d$x - .wc$origin[1], y = d$y - .wc$origin[2])
}

colour_info <- function(col, alpha, n) {
  col <- rep_len(col, n)
  ok <- !is.na(col) & col != "transparent"
  rgba <- grDevices::col2rgb(ifelse(ok, col, "white"), alpha = TRUE)
  a <- rgba[4, ] / 255 * rep_len(alpha %||% 1, n)
  ok <- ok & a > 0
  list(col = grDevices::rgb(rgba[1, ], rgba[2, ], rgba[3, ], maxColorValue = 255),
       alpha = a, ok = ok)
}

just_num <- function(just, hjust, vjust) {
  h <- v <- 0.5
  if (is.numeric(just)) {
    h <- just[1]; v <- just[length(just)]
  } else if (length(just) == 1) {
    if (just %in% c("left", "right")) h <- c(left = 0, right = 1)[[just]]
    if (just %in% c("bottom", "top")) v <- c(bottom = 0, top = 1)[[just]]
  } else {
    h <- c(left = 0, right = 1, centre = 0.5, center = 0.5)[[just[1]]]
    v <- c(bottom = 0, top = 1, centre = 0.5, center = 0.5)[[just[2]]]
  }
  list(h = hjust %||% h, v = vjust %||% v)
}

split_ids <- function(n, id, id.lengths) {
  if (!is.null(id)) return(split(seq_len(n), id))
  if (!is.null(id.lengths)) return(split(seq_len(n), rep(seq_along(id.lengths), id.lengths)))
  list(seq_len(n))
}

# A filled shape's border, as closed brush strokes.
outlines <- function(g, alpha, rings) {
  ci <- colour_info(gp_value(g, "col"), alpha, length(rings))
  lwd <- rep_len(gp_value(g, "lwd"), length(rings))
  lty <- gp_value(g, "lty")
  if (identical(lty, "blank") || identical(lty, 0)) return(list())
  out <- list()
  for (k in which(ci$ok & lwd > 0)) {
    r <- rings[[k]]
    if (length(r$x) > 1)
      out[[length(out) + 1]] <- list(type = "line", x = c(r$x, r$x[1]), y = c(r$y, r$y[1]),
                                     col = ci$col[k], alpha = ci$alpha[k], lwd = lwd[k])
  }
  out
}

record_shapes <- function(g) {
  alpha <- gp_value(g, "alpha")
  out <- list()
  poly <- function(x, y, col, a) list(type = "poly", x = x, y = y, col = col, alpha = a)

  if (inherits(g, "rect")) {
    n <- max(length(g$x), length(g$y), length(g$width), length(g$height))
    idx <- function(u) u[rep_len(seq_along(u), n)]
    j <- just_num(g$just, g$hjust, g$vjust)
    wd <- idx(g$width); ht <- idx(g$height)
    p0 <- dev_xy(idx(g$x) - j$h * wd, idx(g$y) - j$v * ht)
    p1 <- dev_xy(idx(g$x) + (1 - j$h) * wd, idx(g$y) + (1 - j$v) * ht)
    ci <- colour_info(gp_value(g, "fill"), alpha, n)
    for (i in which(ci$ok))
      out[[length(out) + 1]] <- poly(c(p0$x[i], p1$x[i], p1$x[i], p0$x[i]),
                                     c(p0$y[i], p0$y[i], p1$y[i], p1$y[i]),
                                     ci$col[i], ci$alpha[i])
    out <- c(out, outlines(g, alpha, lapply(seq_len(n), function(i)
      list(x = c(p0$x[i], p1$x[i], p1$x[i], p0$x[i]), y = c(p0$y[i], p0$y[i], p1$y[i], p1$y[i])))))
  } else if (inherits(g, c("polygon", "pathgrob"))) {
    p <- dev_xy(g$x, g$y)
    grp <- if (inherits(g, "pathgrob")) {
      split_ids(length(p$x), g$id %||% g$pathId, g$id.lengths %||% g$pathId.lengths)
    } else split_ids(length(p$x), g$id, g$id.lengths)
    ci <- colour_info(gp_value(g, "fill"), alpha, length(grp))
    for (k in which(ci$ok))
      out[[length(out) + 1]] <- poly(p$x[grp[[k]]], p$y[grp[[k]]], ci$col[k], ci$alpha[k])
    out <- c(out, outlines(g, alpha, lapply(grp, function(ii) list(x = p$x[ii], y = p$y[ii]))))
  } else if (inherits(g, "points")) {
    p <- dev_xy(g$x, g$y)
    n <- length(p$x)
    pch <- rep_len(g$pch %||% 1, n)
    fs <- rep_len(gp_value(g, "fontsize"), n)
    size <- g$size %||% grid::unit(1, "char")
    r <- if (identical(grid::unitType(size)[1], "char")) {
      rep_len(as.numeric(size), n) * fs / 72 * 0.375
    } else rep_len(grid::convertWidth(size, "inches", valueOnly = TRUE), n) / 2
    filled <- pch %in% 21:25
    col <- ifelse(filled, rep_len(gp_value(g, "fill"), n), rep_len(gp_value(g, "col"), n))
    ci <- colour_info(col, alpha, n)
    for (i in which(ci$ok & !is.na(pch) & is.finite(p$x) & is.finite(p$y)))
      out[[length(out) + 1]] <- list(type = "drop", x = p$x[i], y = p$y[i],
                                     r = max(r[i], 0.008), col = ci$col[i],
                                     alpha = ci$alpha[i])
  } else if (inherits(g, c("polyline", "lines"))) {
    p <- dev_xy(g$x, g$y)
    grp <- if (inherits(g, "polyline")) split_ids(length(p$x), g$id, g$id.lengths)
           else list(seq_along(p$x))
    ci <- colour_info(gp_value(g, "col"), alpha, length(grp))
    lwd <- rep_len(gp_value(g, "lwd"), length(grp))
    for (k in which(ci$ok)) {
      ii <- grp[[k]]
      ii <- ii[is.finite(p$x[ii]) & is.finite(p$y[ii])]
      if (length(ii) > 1)
        out[[length(out) + 1]] <- list(type = "line", x = p$x[ii], y = p$y[ii],
                                       col = ci$col[k], alpha = ci$alpha[k], lwd = lwd[k])
    }
  } else if (inherits(g, "segments")) {
    p0 <- dev_xy(g$x0, g$y0); p1 <- dev_xy(g$x1, g$y1)
    n <- length(p0$x)
    ci <- colour_info(gp_value(g, "col"), alpha, n)
    lwd <- rep_len(gp_value(g, "lwd"), n)
    for (i in which(ci$ok))
      out[[length(out) + 1]] <- list(type = "line", x = c(p0$x[i], p1$x[i]),
                                     y = c(p0$y[i], p1$y[i]), col = ci$col[i],
                                     alpha = ci$alpha[i], lwd = lwd[i])
  }
  out
}

#' A theme for painted plots
#'
#' A classic theme lettered in ink, with every background cleared so the
#' paper of [watercolor()] shows through.
#'
#' @param base_size Base font size.
#' @param base_family Font family.
#' @param ink Colour of text and axis lines.
#' @return A ggplot2 theme.
#' @examples
#' library(ggplot2)
#' ggplot(mtcars, aes(wt, mpg)) + geom_point() + theme_paper()
#' @export
theme_paper <- function(base_size = 12, base_family = "serif",
                        ink = nightingale_palette()[["ink"]]) {
  ggplot2::theme_classic(base_size = base_size, base_family = base_family) +
    ggplot2::theme(
      plot.background = ggplot2::element_blank(),
      panel.background = ggplot2::element_blank(),
      legend.background = ggplot2::element_blank(),
      legend.key = ggplot2::element_blank(),
      strip.background = ggplot2::element_blank(),
      text = ggplot2::element_text(colour = ink, face = "italic"),
      axis.text = ggplot2::element_text(colour = ink),
      axis.line = ggplot2::element_line(colour = ink, linewidth = 0.4),
      axis.ticks = ggplot2::element_line(colour = ink, linewidth = 0.4),
      plot.title = ggplot2::element_text(size = base_size * 1.4)
    )
}

#' @rdname scale_fill_watercolor
#' @export
scale_colour_watercolor <- function(...) {
  ggplot2::discrete_scale("colour", palette = watercolor_pal(), ...)
}
