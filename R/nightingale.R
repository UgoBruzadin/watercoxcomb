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
  c(disease = "#86A3A2",   # blue-grey: zymotic (preventable) disease
    wounds  = "#D7826B",   # salmon red: wounds
    other   = "#2B2520",   # iron-gall ink: all other causes
    ink     = "#2B2520",
    paper   = "#E4D2BD")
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
#' @param seed Random seed, so a painting can be reproduced exactly.
#' @param layers Layers per wash; lower it for quick drafts.
#' @param family Font family for the lettering. A script font such as
#'   `"Snell Roundhand"` or `"Apple Chancery"` looks closest to the
#'   original, where the device supports it.
#' @param notes Whether to letter Nightingale's explanatory notes.
#' @return Nothing; called to draw on the current device.
#' @examples
#' \donttest{
#' nightingale_wash(layers = 10)
#' }
#' @export
nightingale_wash <- function(data = watercoxcomb::nightingale,
                             palette = nightingale_palette(), seed = 1858,
                             layers = 20, family = "serif", notes = TRUE) {
  if (!is.null(seed)) set.seed(seed)
  ink <- palette[["ink"]]
  paper(c(0, 16), c(0, 11), col = palette[["paper"]], stain = 0.9)

  v <- as.matrix(data[, c("Disease.rate", "Wounds.rate", "Other.rate")])
  colnames(v) <- c("disease", "wounds", "other")
  lab <- month.name[as.integer(format(data$Date, "%m"))]
  yr <- format(data$Date, "%Y")
  ends <- lab %in% c("April", "January", "March")
  lab[ends] <- paste(lab[ends], yr[ends])

  k <- 4.25 / sqrt(max(v))        # one scale for both roses, as in the original
  cols <- palette[c("disease", "wounds")]
  right <- c(11.9, 7.35); left <- c(4.2, 7.35)

  graphics::lines(c(left[1] - 2.2, left[1] + 1.7, right[1]),
                  c(left[2], left[2] - 1.9, right[2]),
                  lty = 3, col = with_alpha(ink, 0.7), lwd = 1.2)

  coxcomb_wash(v[1:12, ], right[1], right[2], scale = k, cols = cols,
               outline = "other", labels = lab[1:12], layers = layers,
               ink = ink, family = family, cex = 0.95)
  coxcomb_wash(v[13:24, ], left[1], left[2], scale = k, cols = cols,
               outline = "other", labels = lab[13:24], layers = layers,
               ink = ink, family = family, cex = 0.72, label_min = 0.7)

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
