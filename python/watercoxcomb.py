"""watercoxcomb.py: watercolor charts in the style of Florence Nightingale.

A one-file Python port of the R package watercoxcomb
(https://github.com/UgoBruzadin/watercoxcomb). Needs numpy and matplotlib.

The paint is simulated on a pixel canvas, following Curtis et al. (1997),
"Computer-generated watercolor", SIGGRAPH '97:

* pigment densities are composited over the paper with Kubelka-Munk mixing,
  so overlapping washes glaze like real pigment instead of alpha-blending;
* each wash gets a ragged edge, edge darkening, an uneven body, backruns
  ("cauliflowers") and granulation into the paper's tooth;
* the paper is cold-press: lit tooth, cellulose fibres, yellowing, foxing
  and tide marks.

Ink lines and lettering are ordinary matplotlib artists drawn above the
painted image.

Quick start::

    import watercoxcomb as wc
    cv = wc.sheet((-6, 6), (-6, 6), seed=1)
    cv.coxcomb([[5, 2], [9, 3], [14, 6], [20, 4], [12, 8], [6, 3]],
               series=["a", "b"], labels=["Jan", "Feb", "Mar", "Apr", "May", "Jun"])
    cv.save("rose.png")

Run ``python watercoxcomb.py`` to paint Nightingale's 1858 diagram.
"""

from __future__ import annotations

import os
import warnings

import numpy as np
import matplotlib

if __name__ == "__main__":
    matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib import font_manager
from matplotlib.collections import Collection, PathCollection
from matplotlib.colors import to_hex, to_rgb, to_rgba
from matplotlib.lines import Line2D
from matplotlib.patches import Patch

__all__ = ["Canvas", "sheet", "watercolor", "animate", "use_style", "PALETTE", "WATERCOLORS", "watercolor_pal",
           "NIGHTINGALE", "nightingale", "pick_font", "script_font"]

PALETTE = {
    "disease": "#8FA3A3",  # blue-grey: zymotic (preventable) disease
    "wounds": "#D98A72",   # salmon red: wounds
    "other": "#2B2520",    # iron-gall ink: all other causes
    "ink": "#2B2520",
    "paper": "#E4D2BD",
}

WATERCOLORS = ["#8FA3A3", "#D98A72", "#C2A25E", "#7F8FB0", "#9C7E98",
               "#8EA27A", "#B9776E", "#6F8C8A"]


def watercolor_pal(n: int) -> list[str]:
    """n muted, pigment-like colours, led by Nightingale's blue-grey and salmon."""
    return [WATERCOLORS[i % len(WATERCOLORS)] for i in range(n)]


def pick_font(*names: str) -> str:
    """The first font family installed among `names`, else 'serif'."""
    have = {f.name for f in font_manager.fontManager.ttflist}
    for n in names:
        if n in have:
            return n
    return "serif"


_BUNDLED_FONT = os.path.join(os.path.dirname(os.path.abspath(__file__)),
                             "fonts", "PinyonScript-Regular.ttf")


def script_font(*prefer: str) -> str:
    """A script font for the lettering, as in Nightingale's manuscript.

    The first of `prefer` that is installed (by default Snell Roundhand and
    Apple Chancery, which come with macOS); otherwise Pinyon Script, a free
    look-alike that ships next to this file in fonts/ (SIL Open Font
    License) and is loaded into matplotlib for this session.
    """
    prefer = prefer or ("Snell Roundhand", "Apple Chancery")
    found = pick_font(*prefer, "Pinyon Script")
    if found != "serif":
        return found
    if os.path.exists(_BUNDLED_FONT):
        font_manager.fontManager.addfont(_BUNDLED_FONT)
        return "Pinyon Script"
    warnings.warn("No script font found, so the lettering is serif. Put "
                  "fonts/PinyonScript-Regular.ttf from the watercoxcomb repo "
                  "next to watercoxcomb.py, or install Pinyon Script from "
                  "Google Fonts.", stacklevel=2)
    return "serif"


# --------------------------------------------------------------------------
# Noise and colour helpers
# --------------------------------------------------------------------------

def _interp_weights(n, cells):
    t = np.linspace(0, cells, n)
    i0 = np.minimum(np.floor(t), cells - 1).astype(int)
    f = t - i0
    f = f * f * (3 - 2 * f)
    w = np.zeros((n, cells + 1))
    w[np.arange(n), i0] = 1 - f
    w[np.arange(n), i0 + 1] = f
    return w


def _value_noise(rng, nr, nc, cell):
    cr = max(1, int(np.ceil(nr / cell)))
    cc = max(1, int(np.ceil(nc / cell)))
    m = rng.random((cr + 1, cc + 1))
    return _interp_weights(nr, cr) @ m @ _interp_weights(nc, cc).T


def _fbm(rng, nr, nc, cell, octaves=4, gain=0.5):
    """Fractal value noise, standardised to mean 0 and sd 1."""
    out = np.zeros((nr, nc))
    amp = 1.0
    for _ in range(octaves):
        out += amp * (_value_noise(rng, nr, nc, cell) if cell >= 2
                      else rng.random((nr, nc)))
        amp *= gain
        cell /= 2
    return (out - out.mean()) / out.std(ddof=1)


def _smoothstep(e0, e1, x):
    t = np.clip((x - e0) / (e1 - e0), 0, 1)
    return t * t * (3 - 2 * t)


def _srgb_to_lin(c):
    c = np.asarray(c, float)
    return np.where(c <= 0.04045, c / 12.92, ((c + 0.055) / 1.055) ** 2.4)


def _lin_to_srgb(c):
    c = np.clip(c, 0, 1)
    return np.where(c <= 0.0031308, 12.92 * c, 1.055 * c ** (1 / 2.4) - 0.055)


def _ks_of(r):
    """Kubelka-Munk ratio K/S for a reflectance in linear light."""
    r = np.clip(r, 0.004, 0.996)
    return (1 - r) ** 2 / (2 * r)


def _box_blur(m, k=2):
    out = sum(np.roll(m, -i, axis=1) for i in range(k)) / k
    return sum(np.roll(out, -i, axis=0) for i in range(k)) / k


def _sdf_polygon(X, Y, x, y):
    """Signed distance from every pixel to a polygon (positive inside)."""
    dmin = np.full(X.shape, np.inf)
    inside = np.zeros(X.shape, bool)
    n = len(x)
    j = n - 1
    with np.errstate(divide="ignore", invalid="ignore"):
        for i in range(n):
            ax, ay = x[j], y[j]
            ex, ey = x[i] - ax, y[i] - ay
            l2 = ex * ex + ey * ey
            t = np.clip(((X - ax) * ex + (Y - ay) * ey) / l2, 0, 1) if l2 > 0 else 0.0
            dmin = np.minimum(dmin, (X - ax - t * ex) ** 2 + (Y - ay - t * ey) ** 2)
            inside ^= ((ay > Y) != (y[i] > Y)) & (X < ex * (Y - ay) / ey + ax)
            j = i
    return np.where(inside, 1.0, -1.0) * np.sqrt(dmin)


def _thin_polygon(x, y, tol):
    """Drop vertices closer than `tol` to the last one kept."""
    if len(x) < 60:
        return x, y
    keep = np.zeros(len(x), bool)
    keep[0] = True
    lx, ly, tol2 = x[0], y[0], tol * tol
    for i in range(1, len(x)):
        if (x[i] - lx) ** 2 + (y[i] - ly) ** 2 >= tol2:
            keep[i] = True
            lx, ly = x[i], y[i]
    return x[keep], y[keep]


def _polygon_area(x, y):
    return abs(np.sum(x * np.roll(y, -1) - np.roll(x, -1) * y)) / 2


def _wedge_xy(x0, y0, r, a1, a2, r_in=0.0):
    a = np.linspace(a1, a2, max(4, int(np.ceil(abs(a2 - a1) / (np.pi / 60)))))
    if r_in <= 0:
        return (np.r_[x0, x0 + r * np.cos(a)], np.r_[y0, y0 + r * np.sin(a)])
    return (x0 + np.r_[r * np.cos(a), r_in * np.cos(a[::-1])],
            y0 + np.r_[r * np.sin(a), r_in * np.sin(a[::-1])])


# --------------------------------------------------------------------------
# The canvas
# --------------------------------------------------------------------------

class Canvas:
    """A sheet of watercolor paper laid over a rectangle of data space.

    Washes accumulate as pigment densities; `render()` composites them over
    the paper. If an `ax` is given, `show()` draws the sheet into it, and the
    ink helpers (`ink_line`, `text`, `coxcomb`) draw on it too.

    Parameters
    ----------
    xlim, ylim : the rectangle covered, in data units.
    res : pixels per data unit.
    color : the sheet's colour.
    age : yellowing, foxing and tide marks, 0 to 1.
    grain : strength of the paper tooth and fibres, 0 to 1.
    edges : darken the sheet toward its edges.
    seed : random seed, so a painting can be reproduced exactly.
    ax : optional matplotlib Axes to draw on.
    record : keep every brush mark, in order, so `animate()` can replay the
        painting. Costs memory; the finished picture is the same either way.
    """

    def __init__(self, xlim, ylim, res=100, color=PALETTE["paper"], age=0.5,
                 grain=0.6, edges=True, seed=None, ax=None, record=False):
        self.rng = rng = np.random.default_rng(seed)
        self.events = [] if record else None
        self._op = 0                                  # one per brush mark
        self._trng = np.random.default_rng(None if seed is None else seed + 7)
        self.image = None
        self.ax = ax
        self.xlim, self.ylim = tuple(xlim), tuple(ylim)
        self.res = res
        x0, x1 = self.xlim
        y0, y1 = self.ylim
        self.nc = nc = max(2, round((x1 - x0) * res))
        self.nr = nr = max(2, round((y1 - y0) * res))
        self.px = x0 + (np.arange(nc) + 0.5) / res
        self.py = y1 - (np.arange(nr) + 0.5) / res   # row 0 is the top
        self.pigments: dict[str, dict] = {}

        # Shared noise fields for every wash on this sheet.
        self.edge1 = _fbm(rng, nr, nc, 0.35 * res, 5)
        self.edge2 = _fbm(rng, nr, nc, 0.35 * res, 5)
        self.body1 = _fbm(rng, nr, nc, 1.2 * res, 3)
        self.body2 = _fbm(rng, nr, nc, 1.2 * res, 3)
        self.floc = _fbm(rng, nr, nc, 5, 2)

        # Cold-press tooth: ridged noise gives rounded bumps between hollows.
        tooth = 1 - np.abs(_fbm(rng, nr, nc, 9, 3))
        self.tooth = tooth = (tooth - tooth.mean()) / tooth.std(ddof=1)
        ri = np.minimum(np.arange(nr) + 2, nr - 1)
        ci = np.minimum(np.arange(nc) + 2, nc - 1)
        sh = tooth - tooth[np.ix_(ri, ci)]            # light from the top left
        shade = 1 + grain * 0.035 * sh / sh.std(ddof=1)
        fib = self._fibers(max(1, round(nr * nc / 350)))
        shade *= 1 + grain * 0.05 * np.clip(fib, -2, 2)

        # Ageing: blotchy yellowing, a noisy darker edge, foxing, tide marks.
        a = 0.10 * _smoothstep(-0.3, 2.2, _fbm(rng, nr, nc, 2.5 * res, 4))
        if edges:
            yy = np.linspace(-1, 1, nr)[:, None]
            xx = np.linspace(-1, 1, nc)[None, :]
            edgy = np.maximum(np.abs(xx), np.abs(yy)) + 0.05 * _fbm(rng, nr, nc, 0.6 * res, 3)
            a = a + 0.45 * _smoothstep(0.75, 1.02, edgy)
        fox = self._spots(np.zeros((nr, nc)), round(60 * age), 1.5, 0.04 * res,
                          edge_bias=0.6 if edges else 0)
        fox = self._spots(fox, round(4 * age), 0.15 * res, 0.5 * res)
        tide = self._spots(np.zeros((nr, nc)), rng.poisson(2 * age) + 1,
                           0.4 * res, 1.6 * res, ring=True)
        a = np.minimum(age * (a + 0.35 * np.minimum(fox, 1.2)
                              + 0.10 * np.minimum(tide, 1.5)), 0.85)
        base = _srgb_to_lin(to_rgb(color))
        brown = np.array([0.80, 0.60, 0.38])          # what ageing lets through
        self.paper = (base * (1 - a[..., None] * (1 - brown))) * shade[..., None]

    # ---- paper texture ---------------------------------------------------

    def _fibers(self, n, length=28):
        """Short, gently curving threads, some lighter and some darker."""
        rng, nr, nc = self.rng, self.nr, self.nc
        x = rng.uniform(0, nc - 1, n)
        y = rng.uniform(0, nr - 1, n)
        ang = rng.uniform(0, 2 * np.pi, n)
        bend = rng.normal(0, 0.06, n)
        keep = rng.integers(6, length + 1, n)
        val = rng.choice([-1, 1, 1], n) * rng.uniform(0.4, 1, n)
        f = np.zeros(nr * nc)
        for s in range(1, length + 1):
            ang = ang + bend + rng.normal(0, 0.05, n)
            x = x + 0.8 * np.cos(ang)
            y = y + 0.8 * np.sin(ang)
            ok = (s <= keep) & (x >= 0) & (x <= nc - 1) & (y >= 0) & (y <= nr - 1)
            np.add.at(f, np.round(y[ok]).astype(int) * nc + np.round(x[ok]).astype(int), val[ok])
        return _box_blur(f.reshape(nr, nc), 2)

    def _spots(self, field, n, rmin, rmax, edge_bias=0.0, ring=False):
        """Soft roundish marks with an irregular outline, added to `field`."""
        rng = self.rng
        nr, nc = field.shape
        rmax = max(rmax, rmin * 1.5)
        for _ in range(int(n)):
            cx, cy = rng.uniform(0, nc - 1), rng.uniform(0, nr - 1)
            if rng.random() < edge_bias:              # foxing gathers at edges
                u = rng.beta(1, 6)
                if rng.random() < 0.5:
                    u = 1 - u
                if rng.random() < 0.5:
                    cx = u * (nc - 1)
                else:
                    cy = u * (nr - 1)
            r = np.exp(rng.uniform(np.log(rmin), np.log(rmax)))
            m = np.ceil(r * 1.8)
            r0, r1 = int(max(0, np.floor(cy - m))), int(min(nr - 1, np.ceil(cy + m)))
            c0, c1 = int(max(0, np.floor(cx - m))), int(min(nc - 1, np.ceil(cx + m)))
            if r1 - r0 < 1 or c1 - c0 < 1:
                continue
            dy = (np.arange(r0, r1 + 1) - cy)[:, None]
            dx = (np.arange(c0, c1 + 1) - cx)[None, :]
            d = np.sqrt(dy ** 2 + dx ** 2)
            th = np.arctan2(dy, dx)
            wob = r * (1 + 0.18 * np.sin(3 * th + rng.uniform(0, 6))
                       + 0.1 * np.sin(7 * th + rng.uniform(0, 6)))
            if ring:
                v = np.exp(-((d - wob) / (0.06 * r + 1)) ** 2) + 0.12 * (d < wob)
            else:
                v = (1 - _smoothstep(0.3 * wob, wob, d)) * rng.uniform(0.4, 1)
            field[r0:r1 + 1, c0:c1 + 1] += v
        return field

    # ---- pigment ---------------------------------------------------------

    def _block(self, xr, yr):
        cols = np.flatnonzero((self.px >= xr[0]) & (self.px <= xr[1]))
        rows = np.flatnonzero((self.py >= yr[0]) & (self.py <= yr[1]))
        if not len(cols) or not len(rows):
            return None
        rs, cs = slice(rows[0], rows[-1] + 1), slice(cols[0], cols[-1] + 1)
        X, Y = np.meshgrid(self.px[cs], self.py[rs])
        return rs, cs, X, Y

    def _edge_noise(self, rs, cs):
        phi = self.rng.uniform(0, 2 * np.pi)
        return np.cos(phi) * self.edge1[rs, cs] + np.sin(phi) * self.edge2[rs, cs]

    def _add_pigment(self, rs, cs, dens, color, granulation, flat=None, t=None):
        """Add pigment to a block. When recording, also keep `flat` (the wet
        wash before pigment drifts to its rim and backruns form) and `t`
        (when, from 0 to 1 within the mark, the brush reaches each pixel)."""
        key = to_hex(color)
        if self.events is not None:
            final = np.maximum(dens, 0)
            self.events.append({
                "op": self._op, "key": key, "rs": rs, "cs": cs, "final": final,
                "flat": final if flat is None else np.maximum(flat, 0),
                "t": np.zeros(final.shape) if t is None else np.clip(t, 0, 1),
            })
        p = self.pigments.get(key)
        if p is None:
            p = self.pigments[key] = {
                "ks": _ks_of(_srgb_to_lin(to_rgb(color))),
                "gran": granulation,
                "dens": np.zeros((self.nr, self.nc)),
            }
        p["dens"][rs, cs] += np.maximum(dens, 0)

    def wash(self, x, y, color, density=0.8, edge=0.9, roughness=1.0,
             blooms=None, granulation=0.35):
        """Paint a polygon as one watercolor wash.

        density : amount of pigment; 1 gives roughly `color`.
        edge : strength of edge darkening (pigment carried to the rim).
        roughness : raggedness of the edge.
        blooms : number of backruns; None picks 0 to 2 at random.
        granulation : how much pigment settles into the paper grain, 0 to 1.
        """
        self._op += 1
        x, y = _thin_polygon(np.asarray(x, float), np.asarray(y, float), 1 / self.res)
        res, rng = self.res, self.rng
        size = np.sqrt(_polygon_area(x, y))
        if size <= 0:
            return self
        amp = roughness * (0.003 * size + 0.8 / res)
        m = 5 * amp + 2 / res
        b = self._block((x.min() - m, x.max() + m), (y.min() - m, y.max() + m))
        if b is None:
            return self
        rs, cs, X, Y = b
        # A slight outward bleed lets neighbouring washes meet in a thin,
        # darker seam instead of leaving slivers of bare paper between them.
        dn = _sdf_polygon(X, Y, x, y) + amp * np.maximum(1 + self._edge_noise(rs, cs), 0.3)
        cover = _smoothstep(-0.8 / res, 0.8 / res, dn)
        w = max(0.035 * size, 2.5 / res)
        rim = np.exp(-np.maximum(dn, 0) / w)
        phi = rng.uniform(0, 2 * np.pi)
        body = np.cos(phi) * self.body1[rs, cs] + np.sin(phi) * self.body2[rs, cs]
        dens = density * (1 + 0.22 * body) * (1 + edge * rim)

        if blooms is None:
            blooms = rng.binomial(2, 0.35) if size * res > 60 else 0
        for _ in range(blooms):
            ok = np.flatnonzero(dn > 0.3 * size)
            if not len(ok):
                break
            c0 = rng.choice(ok)
            rb = rng.uniform(0.15, 0.32) * size
            db = (rb * (1 + 0.45 * self._edge_noise(rs, cs))
                  - np.hypot(X - X.flat[c0], Y - Y.flat[c0]))
            wb = w * 0.8
            dens = (dens * (1 - 0.5 * _smoothstep(-wb, wb, db))
                    + density * 0.9 * np.exp(-np.abs(db) / wb))
        flat = t = None
        if self.events is not None:
            # The wash is laid from the top down, the wet front a little ragged.
            a = self._trng.normal(0, 0.35)
            proj = np.sin(a) * X - np.cos(a) * Y
            inside = proj[cover > 0.5]
            lo, hi = (inside.min(), inside.max()) if inside.size else (proj.min(), proj.max())
            ph = self._trng.uniform(0, 2 * np.pi)
            t = ((proj - lo) / max(hi - lo, 1e-9)
                 + 0.06 * (np.cos(ph) * self.edge1[rs, cs] + np.sin(ph) * self.edge2[rs, cs]))
            flat = density * (1 + 0.22 * body) * cover
        self._add_pigment(rs, cs, dens * cover, color, granulation, flat, t)
        return self

    def rect(self, x0, y0, x1, y1, color, **kw):
        """Wash a rectangle (a watercolor bar)."""
        return self.wash([x0, x1, x1, x0], [y0, y0, y1, y1], color, **kw)

    def splatter(self, x=None, y=None, color=PALETTE["wounds"], spread=0.6, n=40,
                 size=0.03, density=0.9):
        """Flick a loaded brush at the paper: drops, satellites and streaks."""
        self._op += 1
        rng, res = self.rng, self.res
        if x is None:
            x = rng.uniform(*self.xlim)
        if y is None:
            y = rng.uniform(*self.ylim)
        direction = rng.uniform(0, 2 * np.pi)
        for _ in range(n):
            d = spread * rng.exponential(1 / 2.2)
            a = direction + rng.normal(0, 0.9)
            cx, cy = x + d * np.cos(a), y + d * np.sin(a)
            r = max(size * rng.lognormal(0, 0.7) * np.exp(-d / spread), 0.8 / res)
            stretch = 1 + 2.5 * rng.beta(1, 4) * (d / spread)
            m = r * stretch * 1.6
            b = self._block((cx - m, cx + m), (cy - m, cy + m))
            if b is None:
                continue
            rs, cs, X, Y = b
            u = (X - cx) * np.cos(a) + (Y - cy) * np.sin(a)
            v = -(X - cx) * np.sin(a) + (Y - cy) * np.cos(a)
            dn = r * (1 + 0.15 * self._edge_noise(rs, cs)) - np.hypot(u / stretch, v)
            cover = _smoothstep(-0.7 / res, 0.7 / res, dn)
            rim = np.exp(-np.maximum(dn, 0) / max(0.25 * r, 1 / res))
            self._add_pigment(rs, cs, density * rng.uniform(0.5, 1.2)
                              * (0.55 + 0.9 * rim) * cover, color, 0.3)
        return self

    def stroke(self, x, y, color, width=0.15, dry=0.5, density=0.8, taper=True):
        """Drag a brush along a path. `dry` near 1 gives dry-brush streaks.
        With taper=False the stroke keeps its width to the ends (chart lines)."""
        self._op += 1
        rng, res = self.rng, self.res
        x, y = np.asarray(x, float), np.asarray(y, float)
        s = np.r_[0, np.cumsum(np.hypot(np.diff(x), np.diff(y)))]
        at = np.linspace(0, s[-1], max(2, int(np.ceil(s[-1] * res / 3))))
        px, py = np.interp(at, s, x), np.interp(at, s, y)
        m = width * 1.5
        b = self._block((px.min() - m, px.max() + m), (py.min() - m, py.max() + m))
        if b is None:
            return self
        rs, cs, X, Y = b
        best = np.full(X.shape, np.inf)
        along = np.zeros(X.shape)
        across = np.zeros(X.shape)
        xs, ys = X[0], Y[:, 0]
        for i in range(len(px) - 1):
            ex, ey = px[i + 1] - px[i], py[i + 1] - py[i]
            l2 = ex * ex + ey * ey
            if l2 == 0:
                continue
            # Only pixels near this segment can be closest to it.
            cj = np.flatnonzero((xs >= min(px[i], px[i + 1]) - m) & (xs <= max(px[i], px[i + 1]) + m))
            ri = np.flatnonzero((ys >= min(py[i], py[i + 1]) - m) & (ys <= max(py[i], py[i + 1]) + m))
            if not len(cj) or not len(ri):
                continue
            w = (slice(ri[0], ri[-1] + 1), slice(cj[0], cj[-1] + 1))
            Xw, Yw = X[w], Y[w]
            t = np.clip(((Xw - px[i]) * ex + (Yw - py[i]) * ey) / l2, 0, 1)
            dx, dy = Xw - px[i] - t * ex, Yw - py[i] - t * ey
            d2 = dx * dx + dy * dy
            closer = d2 < best[w]
            best[w][closer] = d2[closer]
            along[w][closer] = ((at[i] + t * np.sqrt(l2)) / at[-1])[closer]
            across[w][closer] = ((dx * ey - dy * ex) / np.sqrt(l2))[closer]
        # Pressure: the stroke swells, then lifts off with a tapered tail.
        if taper:
            pressure = np.sin(np.pi * np.minimum(along * 1.15, 1)) ** 0.4 * (1 - 0.3 * along)
        else:
            pressure = 1 - 0.15 * along
        half = 0.5 * width * np.maximum(pressure, 0.05)
        dn = half - np.sqrt(best) + 0.08 * width * self._edge_noise(rs, cs)
        cover = _smoothstep(-0.8 / res, 0.8 / res, dn)
        hair = np.interp(np.clip(across / (0.5 * width), -1, 1),
                         np.linspace(-1, 1, 25), rng.random(25))
        dryness = dry * (0.4 + 0.8 * along)          # the brush empties
        catch = _smoothstep(-0.2, 0.6, self.tooth[rs, cs] + 3 * (hair - 0.5)
                            - 2.2 * (dryness - 0.5))
        rim = np.exp(-np.maximum(dn, 0) / (0.12 * width))
        dens = density * (1 + 0.5 * rim * (1 - dry)) * ((1 - dry) + dry * catch) * cover
        flat = None
        if self.events is not None:
            flat = density * ((1 - dry) + dry * catch) * cover
        self._add_pigment(rs, cs, dens, color, 0.4, flat, along)
        return self

    # ---- output ----------------------------------------------------------

    def render(self, dens=None):
        """Composite every pigment over the paper: an (nr, nc, 3) sRGB array.
        `dens` optionally replaces the densities ({colour key: array})."""
        ks = _ks_of(self.paper)
        for key, p in self.pigments.items():
            d = p["dens"] if dens is None else dens.get(key)
            if d is None:
                continue
            if p["gran"] > 0:   # pigment settles into hollows and flocculates
                d = d * np.maximum(0, 1 - p["gran"] * (0.45 * self.tooth - 0.3 * self.floc))
            ks = ks + d[..., None] * p["ks"]
        return _lin_to_srgb(1 + ks - np.sqrt(ks * ks + 2 * ks))

    def show(self, ax=None):
        """Draw the painted sheet into `ax` (beneath any ink)."""
        ax = ax or self.ax
        if self.image is not None and self.image.axes is ax:
            self.image.remove()
        self.image = ax.imshow(self.render(), extent=(*self.xlim, *self.ylim), origin="upper",
                               interpolation="bilinear", zorder=0, aspect="equal")
        ax.set_xlim(*self.xlim)
        ax.set_ylim(*self.ylim)
        return ax

    def save(self, path, **kw):
        """Show the sheet and save its figure."""
        self.show()
        self.ax.figure.savefig(path, **kw)
        return path

    # ---- ink -------------------------------------------------------------

    def ink_line(self, x, y, color=PALETTE["ink"], lw=1.2, wobble=0.015,
                 closed=False, passes=2, **kw):
        """A wobbly, hand-inked line (two slightly offset passes)."""
        x, y = np.asarray(x, float), np.asarray(y, float)
        if closed:
            x, y = np.r_[x, x[0]], np.r_[y, y[0]]
        for _ in range(passes):
            self.ax.plot(x + self.rng.normal(0, wobble, len(x)),
                         y + self.rng.normal(0, wobble, len(y)),
                         color=color, alpha=0.75, lw=lw, zorder=3,
                         solid_capstyle="round", **kw)

    def text(self, x, y, s, size=12, color=PALETTE["ink"], family="serif",
             style="italic", **kw):
        kw.setdefault("ha", "center")
        kw.setdefault("va", "center")
        return self.ax.text(x, y, s, fontsize=size, color=color, family=family,
                            style=style, zorder=4, **kw)

    # ---- charts ----------------------------------------------------------

    def coxcomb(self, values, series=None, labels=None, center=(0, 0), scale=None,
                colors=None, outline=(), start=np.pi, clockwise=True, glaze=True,
                density=0.7, granulation=0.35, ink=PALETTE["ink"], family="serif",
                label_size=11, label_min=0.35):
        """Paint one area-true rose (polar area diagram).

        values : (sectors, series) array of non-negative numbers.
        series : names of the columns (default V1, V2, ...).
        labels : one label per sector, or None.
        scale : radius per sqrt unit of value; share it to compare roses.
        colors : dict series -> pigment, for the washed series.
        outline : series drawn as an inked outline instead of a wash.
        start : angle (radians) where the first sector starts; pi is 9 o'clock.
        glaze : True glazes smaller wedges over larger (pigments mix);
                False paints each larger wedge only as the ring outside the
                next one, keeping colours clean as in Nightingale's original.
        Returns the radii array.
        """
        v = np.nan_to_num(np.asarray(values, float))
        if v.ndim == 1:
            v = v[:, None]
        if (v < 0).any():
            raise ValueError("values must be non-negative")
        n, k = v.shape
        series = list(series) if series is not None else [f"V{i + 1}" for i in range(k)]
        washed = [s for s in series if s not in outline]
        if colors is None:
            colors = dict(zip(washed, watercolor_pal(len(washed))))
        if scale is None:
            scale = 1 / np.sqrt(v.max())
        x0, y0 = center
        step = 2 * np.pi / n * (-1 if clockwise else 1)
        r = scale * np.sqrt(v)
        rmax = r.max() if r.size else 0
        col = {s: i for i, s in enumerate(series)}

        for i in range(n):
            a1 = start + i * step
            ord_ = sorted(washed, key=lambda s: -v[i, col[s]])
            for j, s in enumerate(ord_):
                ri = r[i, col[s]]
                if ri <= 0:
                    continue
                r_in = r[i, col[ord_[j + 1]]] if (not glaze and j < len(ord_) - 1) else 0
                wx, wy = _wedge_xy(x0, y0, ri, a1, a1 + step, r_in)
                self.wash(wx, wy, colors[s], density=density, granulation=granulation)

        for s in outline:
            a = np.concatenate([np.linspace(start + i * step, start + (i + 1) * step, 12)
                                for i in range(n)])
            rr = np.repeat(r[:, col[s]], 12)
            ox, oy = x0 + rr * np.cos(a), y0 + rr * np.sin(a)
            self.ax.fill(ox, oy, color=ink, alpha=0.07, lw=0, zorder=2)
            self.ink_line(ox, oy, color=ink, wobble=rmax * 0.002, closed=True)

        if labels is not None:
            mid = start + (np.arange(n) + 0.5) * step
            rr = np.maximum(r.max(axis=1), label_min * rmax) + 0.06 * rmax
            deg = (np.degrees(mid) - 90) % 360
            deg = np.where((deg > 90) & (deg < 270), deg - 180, deg)
            for i in range(n):
                self.text(x0 + rr[i] * np.cos(mid[i]), y0 + rr[i] * np.sin(mid[i]),
                          str(labels[i]), size=label_size, color=ink, family=family,
                          rotation=deg[i], rotation_mode="anchor")
        return r


def sheet(xlim, ylim, width=10.0, dpi=130, res=None, **kw):
    """A figure filled edge to edge by one sheet of paper.

    width : figure width in inches (height follows the aspect of the limits).
    res : canvas pixels per data unit; by default it matches the figure.
    Other keywords go to Canvas (color, age, grain, edges, seed).
    """
    xr, yr = xlim[1] - xlim[0], ylim[1] - ylim[0]
    fig = plt.figure(figsize=(width, width * yr / xr), dpi=dpi)
    ax = fig.add_axes((0, 0, 1, 1))
    ax.set_axis_off()
    if res is None:
        res = min(width * dpi / xr, 2400 / xr)
    return Canvas(xlim, ylim, res=res, ax=ax, **kw)


# --------------------------------------------------------------------------
# Any matplotlib figure
# --------------------------------------------------------------------------

def use_style(family="serif", ink=PALETTE["ink"], paper=PALETTE["paper"]):
    """Set matplotlib defaults that suit painted charts: pigment colour cycle,
    italic serif ink lettering, no top/right spines, no legend frame."""
    from cycler import cycler
    plt.rcParams.update({
        "font.family": family, "font.style": "italic",
        "text.color": ink, "axes.labelcolor": ink, "axes.edgecolor": ink,
        "xtick.color": ink, "ytick.color": ink, "axes.titlecolor": ink,
        "axes.prop_cycle": cycler(color=WATERCOLORS),
        "axes.facecolor": "none", "figure.facecolor": paper,
        "savefig.facecolor": paper, "axes.spines.top": False,
        "axes.spines.right": False, "legend.frameon": False,
        "axes.linewidth": 0.9, "lines.linewidth": 2.2,
        "patch.edgecolor": "none", "patch.linewidth": 0,
    })


def _circle(x, y, r, n=24):
    a = np.linspace(0, 2 * np.pi, n, endpoint=False)
    return x + r * np.cos(a), y + r * np.sin(a)


def watercolor(fig=None, seed=1, color=PALETTE["paper"], age=0.3, grain=0.6,
               edges=True, density=0.75, granulation=0.35, roughness=0.5, dry=0.15,
               res=None, record=False):
    """Repaint a finished matplotlib figure in watercolor.

    Every filled shape (bars, histograms, pies, fill_between and stackplot
    areas, violins, any Patch or PolyCollection) becomes a wash; lines become
    brush strokes; scatter points and markers become drops. All of it is
    painted onto one sheet of paper behind the whole figure, so washes glaze
    where they overlap. Axes, ticks, text and the legend's text stay as ink.

    Call it last, after the legend and layout (tight_layout etc.) are set;
    the painted shapes replace the originals, which are hidden.
    With record=True the brush marks are kept for `animate()`.
    Returns the Canvas.
    """
    fig = fig or plt.gcf()
    fig.canvas.draw()                       # freeze the layout
    W, H = fig.get_size_inches()
    dpi = fig.dpi
    res = res or min(dpi, 2400 / W)
    cv = Canvas((0, W), (0, H), res=res, color=color, age=age, grain=grain,
                edges=edges, seed=seed, record=record)

    def wash(xy, rgba, **kw):
        xy = np.asarray(xy, float) / dpi    # display pixels -> inches
        if len(xy) >= 3 and np.isfinite(xy).all():
            cv.wash(xy[:, 0], xy[:, 1], rgba[:3], density=density * rgba[3],
                    granulation=granulation, roughness=roughness, **kw)

    def drops(xy, size_pt, rgbas):
        for i, (x, y) in enumerate(np.asarray(xy, float)):
            rgba = rgbas[i % len(rgbas)]
            if rgba[3] == 0 or not np.isfinite([x, y]).all():
                continue
            r = max(size_pt[i % len(size_pt)], 1) / 2 / 72
            cx, cy = _circle(x / dpi, y / dpi, r)
            cv.wash(cx, cy, rgba[:3], density=density * rgba[3] * 1.1,
                    granulation=granulation, blooms=0, edge=1.2)

    for ax in [a for a in fig.axes if a.get_label() != "watercolor-paper"]:
        items = list(ax.patches) + list(ax.collections) + list(ax.lines)
        leg = ax.get_legend()
        if leg is not None:
            items += list(leg.get_patches()) + list(leg.get_lines())
            items += [h for h in getattr(leg, "legend_handles", [])
                      if isinstance(h, Collection)]
        for art in items:
            if not art.get_visible():
                continue
            if isinstance(art, Patch):
                fc = to_rgba(art.get_facecolor())
                if fc[3] == 0:
                    continue
                for poly in art.get_path().to_polygons(art.get_transform()):
                    wash(poly, fc)
            elif isinstance(art, PathCollection):          # scatter
                offs = art.get_offset_transform().transform(art.get_offsets())
                sizes = np.sqrt(art.get_sizes()) if len(art.get_sizes()) else [6.0]
                fcs = art.get_facecolors()
                if not len(fcs):
                    continue
                drops(offs, sizes, fcs)
            elif isinstance(art, Collection):
                fcs = art.get_facecolors()
                if not len(fcs):
                    continue                                  # e.g. LineCollection
                for i, path in enumerate(art.get_paths()):
                    fc = fcs[i % len(fcs)]
                    if fc[3] == 0:
                        continue
                    for poly in path.to_polygons(art.get_transform()):
                        wash(poly, fc)
            elif isinstance(art, Line2D):
                xy = art.get_transform().transform(art.get_xydata()) / dpi
                xy = xy[np.isfinite(xy).all(axis=1)]
                rgba = to_rgba(art.get_color(), art.get_alpha())
                if art.get_linestyle() not in ("None", "none", "", " ") and len(xy) > 1:
                    cv.stroke(xy[:, 0], xy[:, 1], rgba[:3], width=art.get_linewidth() / 72 * 1.3,
                              dry=dry, density=density * 1.7 * rgba[3], taper=False)
                if art.get_marker() not in (None, "None", "none", "", " "):
                    mfc = to_rgba(art.get_markerfacecolor(), art.get_alpha())
                    drops(xy * dpi, [art.get_markersize()], [mfc])
            else:
                continue
            art.set_visible(False)

    bg = fig.add_axes((0, 0, 1, 1), zorder=-10, label="watercolor-paper")
    bg.set_axis_off()
    cv.image = bg.imshow(cv.render(), extent=(0, W, 0, H), origin="upper",
                         interpolation="bilinear", aspect="auto")
    bg.set_xlim(0, W)
    bg.set_ylim(0, H)
    for ax in fig.axes:
        if ax is not bg:
            ax.patch.set_alpha(0)
    fig.patch.set_alpha(0)
    cv.ax = bg
    return cv


# --------------------------------------------------------------------------
# Animation
# --------------------------------------------------------------------------

def _ink_artists(fig, skip):
    """Everything drawn on top of the paint: lines, text, spines, ticks."""
    from matplotlib.text import Text
    out = []
    for a in fig.findobj(lambda a: isinstance(a, (Line2D, Text, Patch, Collection))):
        if a in skip or not a.get_visible():
            continue
        if isinstance(a, Patch) and a.get_facecolor()[3] == 0 and a.get_edgecolor()[3] == 0:
            continue
        if isinstance(a, Text) and not a.get_text():
            continue
        out.append((a, 1.0 if a.get_alpha() is None else a.get_alpha()))
    return out


def animate(cv, path, seconds=10.0, fps=24, drying=0.9, hold=2.0, sketch=0.22,
            dpi=None, progress=False):
    """Replay a recorded painting as a video (.mp4 needs ffmpeg) or a .gif.

    The canvas must have been painted with record=True (``Canvas``, ``sheet``,
    ``watercolor(fig, record=True)`` or ``nightingale(video=...)``) and shown.

    Each wash is laid from the top down with a soft wet front; each stroke
    follows the path of the brush. Wet paint is darker and softer-edged; as
    it dries it pales, pigment gathers at the rim and backruns bloom. The
    ink starts as a faint underdrawing (``sketch`` opacity) and is inked in
    at the end, then the finished sheet is held for ``hold`` seconds.

    seconds : total length. drying : seconds a mark stays wet.
    """
    from matplotlib import animation

    if cv.events is None:
        raise ValueError("paint with record=True to animate")
    if cv.image is None:
        cv.show()
    fig = cv.image.figure
    ev = cv.events
    if not ev:
        raise ValueError("nothing was painted")

    # Schedule the marks: each takes time in proportion to its size, and the
    # next one starts before the last is finished, as a painter's hand would.
    ops = {}
    for e in ev:
        n = float((e["final"] > 0.02).sum())
        ops[e["op"]] = max(ops.get(e["op"], 0.0), n)
    order = sorted(ops)
    dur = {o: max(ops[o], 1.0) ** 0.35 for o in order}
    start, t = {}, 0.0
    for o in order:
        start[o] = t
        t += 0.55 * dur[o]
    end_paint = max(start[o] + dur[o] for o in order)
    ink_time = min(1.2, 0.15 * seconds)
    lead = 0.4                                     # the bare sketch, briefly
    span = seconds - hold - ink_time - lead - drying
    if span <= 0:
        raise ValueError("seconds too short for drying, ink and hold")
    k = span / end_paint
    for e in ev:
        e["t0"] = lead + k * start[e["op"]]
        e["d"] = k * dur[e["op"]]
        e["wet"] = 1.2 * _box_blur(e["flat"], 3)   # wet paint: darker, softer
    paint_done = lead + k * end_paint + drying

    # Per-frame compositing, with everything that does not change cached:
    # the paper's K/S, each pigment's granulation, and a lookup table from
    # linear reflectance to 8-bit sRGB.
    f32 = np.float32
    ks_paper = _ks_of(cv.paper).astype(f32)
    pig = {key: (p["ks"].astype(f32),
                 (np.maximum(0, 1 - p["gran"] * (0.45 * cv.tooth - 0.3 * cv.floc)).astype(f32)
                  if p["gran"] > 0 else None))
           for key, p in cv.pigments.items()}
    lut = np.round(255 * _lin_to_srgb(np.linspace(0, 1, 4096))).astype(np.uint8)

    def composite(dens):
        ks = ks_paper.copy()
        for key, d in dens.items():
            kp, g = pig[key]
            d = d.astype(f32) if g is None else d.astype(f32) * g
            ks += d[..., None] * kp
        r = 1 + ks - np.sqrt(ks * ks + 2 * ks)
        return lut[np.clip(r * 4095, 0, 4095).astype(np.int32)]

    base = {key: np.zeros((cv.nr, cv.nc)) for key in cv.pigments}
    active = list(range(len(ev)))
    ink = _ink_artists(fig, {cv.image, fig.patch} | {a.patch for a in fig.axes})
    n = int(round(seconds * fps))

    def frame(i):
        T = i / fps
        dens = {key: b.copy() for key, b in base.items()}
        keep = []
        for j in active:
            e = ev[j]
            if T < e["t0"]:
                keep.append(j)
                continue
            if T >= e["t0"] + e["d"] + drying:        # dry: bake it in
                base[e["key"]][e["rs"], e["cs"]] += e["final"]
                dens[e["key"]][e["rs"], e["cs"]] += e["final"]
                continue
            keep.append(j)
            u = (T - e["t0"]) / e["d"]
            laid = _smoothstep(e["t"] - 0.05, e["t"], u)
            since = T - (e["t0"] + e["t"] * e["d"])
            wet = 1 - _smoothstep(0, drying, since)
            dens[e["key"]][e["rs"], e["cs"]] += laid * (wet * e["wet"] + (1 - wet) * e["final"])
        active[:] = keep
        cv.image.set_data(composite(dens))
        a = sketch + (1 - sketch) * _smoothstep(paint_done, paint_done + ink_time, T)
        for art, alpha in ink:
            art.set_alpha(alpha * a)
        if progress and i % fps == 0:
            print(f"  frame {i}/{n}", flush=True)
        return [cv.image]

    if str(path).lower().endswith(".gif"):
        writer = animation.PillowWriter(fps=fps)
    else:
        writer = animation.FFMpegWriter(
            fps=fps, codec="libx264", bitrate=-1,
            extra_args=["-pix_fmt", "yuv420p", "-crf", "20",
                        "-vf", "pad=ceil(iw/2)*2:ceil(ih/2)*2"])
    anim = animation.FuncAnimation(fig, frame, frames=n, blit=False, repeat=False)
    anim.save(path, writer=writer, dpi=dpi or fig.dpi)
    for art, alpha in ink:                         # leave the figure as it was
        art.set_alpha(None if alpha == 1.0 else alpha)
    cv.image.set_data(cv.render())
    return path


# --------------------------------------------------------------------------
# Nightingale's diagram
# --------------------------------------------------------------------------

# Deaths per 1000 per annum, British Army in the East (HistData::Nightingale).
# (month, year, zymotic disease, wounds, all other causes)
NIGHTINGALE = [
    ("Apr", 1854, 1.4, 0.0, 7.0), ("May", 1854, 6.2, 0.0, 4.6),
    ("Jun", 1854, 4.7, 0.0, 2.5), ("Jul", 1854, 150.0, 0.0, 9.6),
    ("Aug", 1854, 328.5, 0.4, 11.9), ("Sep", 1854, 312.2, 32.1, 27.7),
    ("Oct", 1854, 197.0, 51.7, 50.1), ("Nov", 1854, 340.6, 115.8, 42.8),
    ("Dec", 1854, 631.5, 41.7, 48.0), ("Jan", 1855, 1022.8, 30.7, 120.0),
    ("Feb", 1855, 822.8, 16.3, 140.1), ("Mar", 1855, 480.3, 12.8, 68.6),
    ("Apr", 1855, 177.5, 17.9, 21.2), ("May", 1855, 171.8, 16.6, 12.5),
    ("Jun", 1855, 247.6, 64.5, 9.6), ("Jul", 1855, 107.5, 37.7, 9.3),
    ("Aug", 1855, 129.9, 44.1, 6.7), ("Sep", 1855, 47.5, 69.4, 5.0),
    ("Oct", 1855, 32.8, 13.6, 4.6), ("Nov", 1855, 56.4, 10.5, 10.1),
    ("Dec", 1855, 25.3, 5.0, 7.8), ("Jan", 1856, 11.4, 0.5, 13.0),
    ("Feb", 1856, 6.6, 0.0, 5.2), ("Mar", 1856, 3.9, 0.0, 9.1),
]

_MONTHS = {"Jan": "January", "Feb": "February", "Mar": "March", "Apr": "April",
           "May": "May", "Jun": "June", "Jul": "July", "Aug": "August",
           "Sep": "September", "Oct": "October", "Nov": "November", "Dec": "December"}


def nightingale(path="nightingale.png", seed=1858, family=None, notes=True,
                stains=True, age=0.6, video=None, seconds=12.0, fps=24):
    """Paint Nightingale's 1858 'Diagram of the Causes of Mortality'.
    Give `video` (an .mp4 or .gif path) to also film it being painted."""
    family = family or script_font()
    pal = PALETTE
    ink = pal["ink"]
    cv = sheet((0, 16), (0, 11), width=13.5, dpi=130, seed=seed, age=age,
               color=pal["paper"], record=video is not None)
    v = np.array([row[2:] for row in NIGHTINGALE])
    lab = []
    for m, yr, *_ in NIGHTINGALE:
        name = _MONTHS[m]
        lab.append(f"{name} {yr}" if m in ("Apr", "Jan", "Mar") else name)
    k = 4.25 / np.sqrt(v.max())        # one scale for both roses
    cols = {"disease": pal["disease"], "wounds": pal["wounds"]}
    right, left = (11.9, 7.35), (4.2, 7.35)
    series = ["disease", "wounds", "other"]

    if stains:
        cv.stroke([13.2, 14.2, 15.3], [1.05, 1.25, 1.1], pal["disease"],
                  width=0.26, dry=0.85)
        cv.splatter(7.4, 2.2, pal["wounds"], spread=0.5, n=25, size=0.035)
        cv.splatter(15.1, 4.2, pal["disease"], spread=0.35, n=12, size=0.03)

    cv.coxcomb(v[:12], series, lab[:12], center=right, scale=k, colors=cols,
               outline=["other"], glaze=False, ink=ink, family=family, label_size=11.4)
    cv.coxcomb(v[12:], series, lab[12:], center=left, scale=k, colors=cols,
               outline=["other"], glaze=False, ink=ink, family=family,
               label_size=8.6, label_min=0.7)
    cv.ax.plot([left[0] - 2.2, left[0] + 1.7, right[0]],
               [left[1], left[1] - 1.9, right[1]], ls=":", color=ink, alpha=0.7,
               lw=0.9, zorder=3)

    def txt(x, y, s, size=12, ha="center"):
        cv.text(x, y, s, size=size, family=family, ha=ha)

    txt(8, 10.55, "Diagram of the Causes of Mortality", 19)
    txt(8, 10.05, "in the Army in the East.", 19)
    txt(1.0, 10.55, "2.  April 1855 to March 1856.", 11.4, "left")
    txt(15.2, 10.55, "1.  April 1854 to March 1855.", 11.4, "right")
    if notes:
        lines = [
            "The Blue wedges represent area for area the deaths",
            "per 1000 per annum among the Troops from Zymotic",
            "Diseases of Mitigable or Preventible types.",
            "The red triangular spaces represent",
            "the Mortality per 1000 per annum from Wounds.",
            "The dark triangular spaces within the black lines represent",
            "the Mortality per 1000 per annum from All Other Causes.",
            "The areas representing the different causes of Mortality are",
            "superimposed one on the other.",
        ]
        for i, s in enumerate(lines):
            txt(0.9, 3.9 - i * 0.36, s, 9.8, "left")
    cv.save(path)
    if video is not None:
        animate(cv, video, seconds=seconds, fps=fps)
    plt.close(cv.ax.figure)
    return path


if __name__ == "__main__":
    import sys
    import time
    t = time.time()
    out = nightingale(sys.argv[1] if len(sys.argv) > 1 else "nightingale.png")
    print(f"wrote {out} in {time.time() - t:.1f}s")
