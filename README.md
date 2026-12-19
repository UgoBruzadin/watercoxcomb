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
ragg::agg_png("nightingale.png", width = 1760, height = 1210, res = 130)
nightingale_wash()   # or family = "serif", "Apple Chancery", ...
dev.off()
```

### Fonts

The lettering is Snell Roundhand, which comes with macOS. Elsewhere
`script_font()` falls back to Pinyon Script, a free look-alike that ships
with the package (SIL Open Font License), and `nightingale_wash()` uses it
automatically. It is loaded for the session, which works on 'ragg' devices
(`ragg::agg_png()`, `ggsave()` when ragg is installed, RStudio's AGG
backend). For any other device, install it once with
`install_script_font()`. Use `family = script_font()` to letter your own
roses the same way.

## ggplot2

`geom_coxcomb_watercolor()` paints a rose in each panel. Facets share one
area scale, so Nightingale's two years are directly comparable:

```r
library(ggplot2)
long <- data.frame(
  month  = factor(rep(nightingale$Month, 3), levels = c(month.abb[4:12], month.abb[1:3])),
  period = rep(ifelse(nightingale$Date < as.Date("1855-04-01"),
                      "April 1854 to March 1855", "April 1855 to March 1856"), 3),
  cause  = factor(rep(c("Disease", "Wounds", "Other"), each = 24),
                  levels = c("Disease", "Wounds", "Other")),
  rate   = c(nightingale$Disease.rate, nightingale$Wounds.rate, nightingale$Other.rate)
)

ggplot(long, aes(month, rate, fill = cause)) +
  geom_coxcomb_watercolor(start = pi) +           # first sector at 9 o'clock
  facet_wrap(~period) +
  scale_fill_watercolor(name = NULL, outline = "Other") +   # "Other" in ink
  labs(title = "Diagram of the Causes of Mortality in the Army in the East") +
  theme_watercolor()
```

![ggplot2 version](man/figures/ggplot.png)

The painting is rendered when the plot is drawn, at the device's
resolution. Use the default Cartesian coordinates, not `coord_polar()`: the
geom lays out the rose itself so it can keep the wedges area-true.

## Any ggplot

`watercolor()` repaints an ordinary ggplot. Bars, areas, ribbons, violins and polygons become washes. Lines become brush strokes, and points become drops. Legend keys are painted too, and axes and text stay as ink.

```r
p <- ggplot(mpg, aes(class, hwy, fill = class)) +
  geom_violin(colour = NA) +
  scale_fill_watercolor()
watercolor(p)                       # print it, or ggsave() it
```

![Four ordinary ggplots, repainted](man/figures/any-ggplot.png)

`theme_paper()` (the default `theme =`) clears the backgrounds so the paper shows through. Use `scale_fill_watercolor()` and `scale_colour_watercolor()` for pigment colours. Python has the same feature: [`watercolor(fig)`](python/) for any matplotlib figure.

## Base graphics and your own data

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

The paint engine is pure base R. Only the geom needs ggplot2. A full
sheet renders in about 2 seconds, and `seed` makes every painting
reproducible without disturbing your own random-number state.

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
