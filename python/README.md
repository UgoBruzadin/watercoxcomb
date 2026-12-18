# watercoxcomb for Python

`watercoxcomb.py` is a one-file Python port of the R package's watercolor engine. It needs only `numpy` and `matplotlib`.

![Nightingale's diagram, painted in Python](nightingale.png)

```bash
pip install numpy matplotlib
python watercoxcomb.py nightingale.png     # paints the figure above
```

## Use it on your own data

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
