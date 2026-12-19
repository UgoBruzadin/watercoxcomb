"""Plain matplotlib charts, repainted in watercolor with one call.

    python any_chart.py [out.png] [--video]
"""

import os
import sys
import time

import numpy as np
import matplotlib

matplotlib.use("Agg")
import matplotlib.pyplot as plt  # noqa: E402

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), ".."))
import watercoxcomb as wc  # noqa: E402

args = [a for a in sys.argv[1:] if not a.startswith("--")]
out = args[0] if args else "any_chart.png"
wc.use_style(family=wc.pick_font("Baskerville", "Georgia", "serif"))

d = np.array([r[2:] for r in wc.NIGHTINGALE])
disease, wounds, other = d.T
t = np.arange(24)
ticks = [0, 6, 12, 18, 23]
ticklab = ["Apr 1854", "Oct", "Apr 1855", "Oct", "Mar 1856"]
blue, red, ochre = wc.WATERCOLORS[:3]

fig, axs = plt.subplots(2, 2, figsize=(12, 8.2), dpi=130)

ax = axs[0, 0]                                   # stacked bars
ax.bar(t, disease, 0.8, color=blue, label="Zymotic disease")
ax.bar(t, wounds, 0.8, bottom=disease, color=red, label="Wounds")
ax.bar(t, other, 0.8, bottom=disease + wounds, color=ochre, label="All other causes")
ax.set_xticks(ticks, ticklab)
ax.set_ylabel("Deaths per 1,000 per year")
ax.set_title("Stacked bars")
ax.legend(loc="upper right")

ax = axs[0, 1]                                   # lines and an area
ax.fill_between(t, disease, color=blue, alpha=0.55)
ax.plot(t, disease, color=blue, label="Zymotic disease")
ax.plot(t, wounds, color=red, label="Wounds")
ax.plot(t, other, color=ochre, marker="o", ms=5, label="All other causes")
ax.set_xticks(ticks, ticklab)
ax.set_title("Lines and a filled area")
ax.legend(loc="upper right")

ax = axs[1, 0]                                   # scatter
ax.scatter(disease, other, s=20 + wounds * 1.6, c=[red if i < 12 else blue for i in t],
           alpha=0.9)
ax.set_xlabel("Zymotic disease")
ax.set_ylabel("All other causes")
ax.set_title("Scatter (size = wounds; red = first year)")

ax = axs[1, 1]                                   # pie
ax.pie([disease.sum(), wounds.sum(), other.sum()], colors=[blue, red, ochre],
       labels=["Disease", "Wounds", "Other"], startangle=90, counterclock=False,
       wedgeprops=dict(linewidth=0))
ax.set_title("Pie")

fig.suptitle("Causes of Mortality in the Army in the East, 1854-56", fontsize=17)
fig.tight_layout()

t0 = time.time()
video = "--video" in sys.argv                    # also film it being painted
cv = wc.watercolor(fig, seed=7, record=video)
fig.savefig(out)
print(f"wrote {out}; painted in {time.time() - t0:.1f}s")
if video:
    mp4 = out.rsplit(".", 1)[0] + ".mp4"
    wc.animate(cv, mp4, seconds=10)
    print(f"wrote {mp4}")
