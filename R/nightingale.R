#' Nightingale's palette
#'
#' Colours matched by eye to the hand-coloured manuscript of the 1858
#' "Diagram of the Causes of Mortality in the Army in the East".
#'
#' @return A named character vector with elements `disease`, `wounds`,
#'   `other`, `ink` and `paper`.
#' @examples
#' nightingale_palette()
#' @export
nightingale_palette <- function() {
  c(disease = "#8FA3A3",   # blue-grey: zymotic (preventable) disease
    wounds  = "#D98A72",   # salmon red: wounds
    other   = "#2B2520",   # iron-gall ink: all other causes
    ink     = "#2B2520",
    paper   = "#E4D2BD")
}

#' Watercolor palette
#'
#' A palette of muted, pigment-like colours that read well as washes, led
#' by Nightingale's blue-grey and salmon.
#'
#' @return A function that takes `n` and returns `n` colours, as ggplot2
#'   palettes do.
#' @examples
#' watercolor_pal()(4)
#' @export
watercolor_pal <- function() {
  cols <- c("#8FA3A3", "#D98A72", "#C2A25E", "#7F8FB0", "#9C7E98",
            "#8EA27A", "#B9776E", "#6F8C8A")
  function(n) {
    if (n > length(cols)) warning("watercolor_pal() has ", length(cols),
                                  " colours; recycling.", call. = FALSE)
    rep_len(cols, n)
  }
}

#' Mortality of the British Army in the East, 1854-1856
#'
#' Monthly death rates (per 1,000 per year) from the Crimean War, as
#' tabulated by Florence Nightingale.
#'
#' @format A data frame with 24 rows and 6 variables:
#' \describe{
#'   \item{Date}{First day of the month.}
#'   \item{Month,Year}{Month abbreviation and year.}
#'   \item{Disease.rate}{Deaths from zymotic (preventable) disease.}
#'   \item{Wounds.rate}{Deaths from wounds.}
#'   \item{Other.rate}{Deaths from all other causes.}
#' }
#' @source Nightingale, F. (1858). *Notes on Matters Affecting the Health,
#'   Efficiency, and Hospital Administration of the British Army*, as
#'   transcribed in the `Nightingale` data of the HistData package.
"nightingale"

#' Repaint Nightingale's rose diagram in watercolor
#'
#' Reproduces the hand-coloured 1858 manuscript of the "Diagram of the
#' Causes of Mortality in the Army in the East": two area-true roses
#' (April 1854 to March 1855 on the right, April 1855 to March 1856 on the
#' left, after the Sanitary Commission arrived), on aged paper, with her
#' explanatory notes.
#'
#' @param data A data frame shaped like [nightingale].
#' @param palette Colours, shaped like [nightingale_palette()].
#' @param seed Random seed, so a painting can be reproduced exactly. The
#'   random-number state is restored afterwards.
#' @param family Font family for the lettering. The default,
#'   [script_font()], uses Snell Roundhand where it is installed (macOS) and
#'   otherwise the free Pinyon Script font bundled with the package.
#' @param notes Whether to letter Nightingale's explanatory notes.
#' @param stains Whether to add the accidents of a working sheet: a flick of
#'   paint, a dry-brush test stroke in the margin, and the like.
#' @param age How aged the paper looks, from 0 to 1; see [paper()].
#' @return Nothing; called to draw on the current device.
#' @examples
#' \donttest{
#' nightingale_wash()
#' }
#' @export
nightingale_wash <- function(data = watercoxcomb::nightingale,
                             palette = nightingale_palette(), seed = 1858,
                             family = script_font(), notes = TRUE, stains = TRUE,
                             age = 0.6) {
  with_seed(seed, draw_nightingale(data, palette, family, notes, stains, age))
}

draw_nightingale <- function(data, palette, family, notes, stains, age) {
  ink <- palette[["ink"]]
  cv <- paper(c(0, 16), c(0, 11), col = palette[["paper"]], age = age)
  on.exit(graphics::par(cv$oldpar))

  v <- as.matrix(data[, c("Disease.rate", "Wounds.rate", "Other.rate")])
  colnames(v) <- c("disease", "wounds", "other")
  lab <- month.name[as.integer(format(data$Date, "%m"))]
  yr <- format(data$Date, "%Y")
  ends <- lab %in% c("April", "January", "March")
  lab[ends] <- paste(lab[ends], yr[ends])

  k <- 4.25 / sqrt(max(v))        # one scale for both roses, as in the original
  cols <- palette[c("disease", "wounds")]
  right <- c(11.9, 7.35); left <- c(4.2, 7.35)

  if (stains) {
    # A test stroke in the margin and a flick of each colour, painted first
    # so the diagram's washes glaze over them where they meet.
    brush_stroke(c(13.2, 14.2, 15.3), c(1.05, 1.25, 1.1), col = cols[["disease"]],
                 width = 0.26, dry = 0.85, draw = FALSE)
    splatter(7.4, 2.2, col = cols[["wounds"]], spread = 0.5, n = 25, size = 0.035,
             draw = FALSE)
    splatter(15.1, 4.2, col = cols[["disease"]], spread = 0.35, n = 12, size = 0.03,
             draw = FALSE)
  }

  coxcomb_wash(v[1:12, ], right[1], right[2], scale = k, cols = cols,
               outline = "other", labels = lab[1:12], glaze = FALSE,
               ink = ink, family = family, cex = 0.95)
  coxcomb_wash(v[13:24, ], left[1], left[2], scale = k, cols = cols,
               outline = "other", labels = lab[13:24], glaze = FALSE,
               ink = ink, family = family, cex = 0.72, label_min = 0.7)

  graphics::lines(c(left[1] - 2.2, left[1] + 1.7, right[1]),
                  c(left[2], left[2] - 1.9, right[2]),
                  lty = 3, col = with_alpha(ink, 0.7), lwd = 1.2)

  txt <- function(x, y, s, cex = 1, adj = 0.5)
    graphics::text(x, y, s, family = family, font = 3, col = ink, cex = cex, adj = adj)
  txt(8, 10.55, "Diagram of the Causes of Mortality", cex = 1.6)
  txt(8, 10.05, "in the Army in the East.", cex = 1.6)
  txt(1.0, 10.55, "2.  April 1855 to March 1856.", cex = 0.95, adj = 0)
  txt(15.2, 10.55, "1.  April 1854 to March 1855.", cex = 0.95, adj = 1)

  if (notes) {
    notes_txt <- c(
      "The Blue wedges represent area for area the deaths",
      "per 1000 per annum among the Troops from Zymotic",
      "Diseases of Mitigable or Preventible types.",
      "The red triangular spaces represent",
      "the Mortality per 1000 per annum from Wounds.",
      "The dark triangular spaces within the black lines represent",
      "the Mortality per 1000 per annum from All Other Causes.",
      "The areas representing the different causes of Mortality are",
      "superimposed one on the other.")
    for (i in seq_along(notes_txt))
      txt(0.9, 3.9 - (i - 1) * 0.36, notes_txt[i], cex = 0.82, adj = 0)
  }
  invisible(NULL)
}
