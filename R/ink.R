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
