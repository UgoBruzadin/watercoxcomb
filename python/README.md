# watercoxcomb for Python

`watercoxcomb.py` is a one-file Python port of the R package's watercolor engine. It needs only `numpy` and `matplotlib`.

![Nightingale's diagram, painted in Python](nightingale.png)

```bash
pip install numpy matplotlib
python watercoxcomb.py nightingale.png     # paints the figure above
```

The lettering is Snell Roundhand, which comes with macOS. On Windows and
Linux, `script_font()` falls back to Pinyon Script, a free look-alike in
`fonts/` (SIL Open Font License), so copy that folder along with
`watercoxcomb.py`. Use `family=wc.script_font()` for your own charts.

## Any matplotlib figure

Make the chart as usual, then call `watercolor(fig)` last. Bars, histograms, pies and filled areas become washes. Lines become brush strokes, and scatter points and markers become drops. Axes and text stay as ink.

```python
import matplotlib.pyplot as plt
import watercoxcomb as wc

wc.use_style()                       # pigment colours, ink lettering
fig, ax = plt.subplots(figsize=(6, 4))
ax.bar(["a", "b", "c"], [3, 5, 2])
ax.plot([0, 1, 2], [2, 4, 3], marker="o")
fig.tight_layout()
wc.watercolor(fig)                   # after the legend and layout
fig.savefig("painted.png")
```

![Plain matplotlib charts, repainted](any_chart.png)

## Watch it being painted

Paint with `record=True`, then `animate()` replays every brush mark as a
video (`.mp4`, needs ffmpeg) or a `.gif`. Each wash goes down from the top
with a wet front, each stroke follows the brush, and wet paint pales as it
dries while pigment gathers at the rims. The ink starts as a faint
underdrawing and is inked in at the end.

```python
cv = wc.watercolor(fig, record=True)       # any matplotlib figure
wc.animate(cv, "chart.mp4", seconds=10)

wc.nightingale("nightingale.png", video="nightingale.mp4")
```

Recording leaves the finished picture exactly the same. A 12-second video
of the Nightingale sheet takes about a minute.

![Nightingale's diagram being painted](painting.gif)

## Rose charts

```python
import watercoxcomb as wc

cv = wc.sheet((-6, 6), (-6, 6), width=6, seed=1)     # a figure filled with paper
cv.coxcomb([[5, 2], [9, 3], [14, 6], [20, 4], [12, 8], [6, 3]],
           series=["a", "b"],
           labels=["Jan", "Feb", "Mar", "Apr", "May", "Jun"],
           colors={"a": "#8FA3A3", "b": "#D98A72"},
           scale=1, glaze=False)   # radius = scale * sqrt(value)
cv.text(0, 5.4, "My rose", size=16)
cv.save("rose.png")
```

`Canvas` objects also have:

- `wash(x, y, color)`: any polygon as one wash.
- `rect(x0, y0, x1, y1, color)`: a watercolor bar.
- `stroke(x, y, color, dry=0.8)`: a brush stroke. With `dry` near 1 it leaves dry-brush streaks.
- `splatter(x, y, color)`: a flick of paint.
- `ink_line(x, y)` and `text(x, y, s)`: hand-inked lines and lettering, drawn as matplotlib artists over the paint.

The wedges in `coxcomb()` are area-true: each radius is `scale * sqrt(value)`. To compare several roses, give them the same `scale`.

The painting follows Curtis et al. (1997), *Computer-generated watercolor*:
- Kubelka-Munk glazing
- edge darkening and ragged edges
- backruns
- granulation into a cold-press paper texture

The R package's README explains each effect.
