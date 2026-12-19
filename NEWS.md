# watercoxcomb 0.4.0

* New `watercolor()`: repaints any ggplot. Filled shapes become washes,
  lines become brush strokes and points become drops, all on one sheet of
  paper. Axes, text and guides stay as ink. It comes with `theme_paper()` and
  `scale_colour_watercolor()`.
* Python: `animate()` films a painting being made, mark by mark, with wet
  paint that dries (`record=True` on `Canvas`, `sheet()` or `watercolor()`;
  `nightingale(video=)`).
* Fonts: the free Pinyon Script font now ships with the package (SIL Open
  Font License). New `script_font()` uses Snell Roundhand where it is
  installed (macOS) and otherwise Pinyon Script, so non-Mac users get the
  script lettering too; `nightingale_wash()` uses it by default.
  `install_script_font()` installs it for devices other than 'ragg'.
  Python gets the same `script_font()`.
* `brush_stroke()` gains `taper =`.
* Dense polygons are thinned before painting, and brush strokes only
  compute the pixels near each segment, so both are much faster.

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
