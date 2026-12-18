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

paper(c(-6.5, 6.5), c(-6.5, 6.5))
coxcomb_wash(v, scale = 5 / sqrt(max(v)), labels = month.name, start = pi / 2,
             cols = c(front = "#86A3A2", rear = "#D7826B"))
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

`wash_polygon()` follows [Tyler Hobbs' watercolor
method](https://www.tylerxhobbs.com/words/a-guide-to-simulating-watercolor-paint-with-generative-art):

1. Resample the shape to evenly spaced vertices and give each one a random
   "wetness".
2. Deform it by recursive midpoint displacement: split every edge and push
   the midpoint by Gaussian noise scaled by the edge's length and wetness.
3. Paint about 20 deformed copies at about 7% opacity, so pigment builds up
   in the middle and the edges stay soft. Every few layers the base shape
   shifts slightly, like a second wet pass.
4. Add a few darker *pools* (shrunken copies around random interior points)
   and a faint dried-pigment line along the edge.

`paper()` supplies the aged background: blurred-noise staining, fine grain,
and foxed edges.

One practical note: PNG devices store colour in 8 bits. If you stack dozens
of layers at 2–3% opacity, the rounding errors pull every colour toward
neutral grey, so keep `alpha` at about 0.06 or above.

Everything is base R graphics with no dependencies, and `seed` makes every
painting reproducible.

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
