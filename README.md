# watercoxcomb

Watercolor coxcombs (polar area or "rose" diagrams) in the style of Florence
Nightingale's hand-coloured 1858 *Diagram of the Causes of Mortality in the
Army in the East*.

![Nightingale's diagram, repainted with watercoxcomb](man/figures/nightingale.png)

The image above is one function call, drawn from Nightingale's own monthly
figures:

```r
# install.packages("remotes")
remotes::install_github("UgoBruzadin/watercoxcomb")

library(watercoxcomb)
png("nightingale.png", width = 1760, height = 1210, res = 130, type = "cairo")
nightingale_wash(family = "Snell Roundhand")   # or "serif", "Apple Chancery", ...
dev.off()
```

## Your own data

`coxcomb_wash()` paints any table of non-negative values. Each row is a
sector and each column is a series. This example uses the monthly average
of front- and rear-seat passengers killed or seriously injured in the UK,
1969–84 (`datasets::Seatbelts`):

```r
sb <- as.data.frame(datasets::Seatbelts)
sb$month <- cycle(datasets::Seatbelts)
v <- aggregate(cbind(front, rear) ~ month, data = sb, FUN = mean)[, -1]

paper(c(-6.5, 6.5), c(-6.5, 6.5), age = 0.3)
coxcomb_wash(v, scale = 5 / sqrt(max(v)), labels = month.name, start = pi / 2,
             cols = c(front = "#7C98A6", rear = "#C9806A"), glaze = FALSE)
splatter(4.6, -4.8, col = "#C9806A")      # a flick of paint, for character
```

<img src="man/figures/custom.png" width="450" alt="Seatbelts data as a watercolor coxcomb">

## Two details worth getting right

- **Area, not radius.** Nightingale scaled her wedges so their *area* matched
  the death rate, which means radius ∝ √value. With `ggplot2::coord_polar()`
  the value sets the radius, and large months look much bigger than they are.
  `coxcomb_wash()` always draws area-true wedges. To compare two roses, give
  them the same `scale`.
- **Overlaid, not stacked.** In the original, each cause starts at the
  centre and the smaller wedges are painted over the larger ones.
  `coxcomb_wash()` does the same. Columns passed to `outline` are drawn as
  inked lines, like her black "all other causes".

## How the watercolor works

![Techniques](man/figures/techniques.png)

Stacking transparent shapes, which was this package's first approach,
always looks flat. Transparency can only fade a colour evenly toward the
paper, while real paint absorbs light, pools, and dries unevenly.
watercoxcomb instead paints onto a pixel canvas and imitates what
watercolor physically does. It follows the effects catalogued by Curtis
et al., [*Computer-Generated Watercolor*](https://grail.cs.washington.edu/projects/watercolor/)
(SIGGRAPH 1997):

| Effect | What happens on paper | How it's simulated |
|---|---|---|
| **Kubelka-Munk glazing** | Pigment layers absorb and scatter light, so thin washes are tints and overlaps mix subtractively | Each pigment gets a per-channel K/S ratio. Densities add up and are composited over the paper's own reflectance |
| **Edge darkening** | As a wash dries, water flows to the rim and carries pigment with it | Extra pigment decays exponentially with distance inside the edge |
| **Ragged edges** | The wet front stops against paper fibres | Fractal noise is added to the shape's signed-distance field |
| **Backruns ("cauliflowers")** | Water creeps back into a drying wash and pushes pigment into a frilly rim | Random blooms thin out their centres and pile pigment along a noisy rim |
| **Granulation** | Heavy pigment settles into the hollows of the paper | Density is scaled by the paper tooth (more in the hollows) plus a fine flocculation mottle |
| **Dry brush** | A dry brush touches only the peaks of the paper | `brush_stroke(dry = )` deposits pigment where tooth and hair streaks allow, and the brush empties along the stroke |
| **Splatter** | Paint flicked from a loaded brush | `splatter()` draws power-law droplets, stretched away from the flick, each with a dried rim |

`paper()` builds the sheet itself:

- cold-press tooth (ridged noise lit from the top left);
- cellulose fibres;
- blotchy yellowing toward a noisy edge;
- foxing spots;
- old tide marks.

The sheet is also the substrate the pigment granulates into.

`coxcomb_wash(glaze = FALSE)` paints each larger wedge only as the ring
outside the smaller one, so the colours stay clean, as in Nightingale's
manuscript. `glaze = TRUE` lets overlapping wedges mix like real pigment
instead.

Everything is base R with no dependencies. A full sheet renders in about
2 seconds, and `seed` makes every painting reproducible.

## See also

[ggwatercolor](https://kjhealy.github.io/ggwatercolor/) by Kieran Healy, a
ggplot2 extension for watercolor maps and Cartesian charts. watercoxcomb
covers the polar case.

## Data

`nightingale` holds the monthly mortality rates per 1,000 per year from
Nightingale (1858), as transcribed in the
[HistData](https://cran.r-project.org/package=HistData) package.

## License

MIT
