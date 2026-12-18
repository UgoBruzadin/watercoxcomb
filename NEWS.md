# watercoxcomb 0.3.0

* New `geom_coxcomb_watercolor()`: area-true watercolor roses in ggplot2,
  one per panel, with a shared area scale across facets. It comes with
  `scale_fill_watercolor()` (including `outline =` for inked series),
  `theme_watercolor()` and `draw_key_wash()`.
* Functions that take a `seed` now restore the user's random-number state.
* `nightingale_wash()` restores graphical parameters on exit.

# watercoxcomb 0.2.0

* Paint engine rebuilt on a pixel canvas: Kubelka-Munk glazing, edge
  darkening, backruns, granulation, dry brush (`brush_stroke()`) and
  splatter (`splatter()`), on cold-press paper with fibres, foxing and tide
  marks.

# watercoxcomb 0.1.0

* First version: `coxcomb_wash()`, `nightingale_wash()`, `paper()`.
