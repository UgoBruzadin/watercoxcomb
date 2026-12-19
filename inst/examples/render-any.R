# Ordinary ggplots, repainted with watercolor(). Writes man/figures/any-ggplot.png.
library(ggplot2)
library(watercoxcomb)
n <- watercoxcomb::nightingale
n$t <- seq_len(nrow(n))
long <- rbind(data.frame(t = n$t, cause = "Zymotic disease", rate = n$Disease.rate),
              data.frame(t = n$t, cause = "Wounds", rate = n$Wounds.rate),
              data.frame(t = n$t, cause = "All other causes", rate = n$Other.rate))
long$cause <- factor(long$cause, c("Zymotic disease", "Wounds", "All other causes"))
brk <- c(1, 7, 13, 19, 24); lab <- c("Apr 1854", "Oct", "Apr 1855", "Oct", "Mar 1856")

p1 <- ggplot(long, aes(t, rate, fill = cause)) + geom_col(width = 0.8) +
  scale_fill_watercolor(name = NULL) + scale_x_continuous(breaks = brk, labels = lab) +
  labs(title = "Stacked bars", x = NULL, y = "Deaths per 1,000 per year") +
  theme(legend.position = "inside", legend.position.inside = c(0.8, 0.8))
p2 <- ggplot(long, aes(t, rate, colour = cause)) +
  geom_area(data = subset(long, cause == "Zymotic disease"), aes(fill = cause),
            alpha = 0.5, colour = NA, show.legend = FALSE) +
  geom_line(linewidth = 1.1) + geom_point(data = subset(long, cause == "All other causes")) +
  scale_colour_watercolor(name = NULL) + scale_fill_watercolor() +
  scale_x_continuous(breaks = brk, labels = lab) +
  labs(title = "Lines and an area", x = NULL, y = NULL) +
  theme(legend.position = "inside", legend.position.inside = c(0.8, 0.8))
p3 <- ggplot(n, aes(Disease.rate, Other.rate, size = Wounds.rate,
                    colour = ifelse(t <= 12, "First year", "Second year"))) +
  geom_point() + scale_colour_manual(name = NULL, values = c("#D98A72", "#8FA3A3")) +
  scale_size_area(max_size = 9, guide = "none") +
  labs(title = "Scatter", x = "Zymotic disease", y = "All other causes")
p4 <- ggplot(mpg, aes(class, hwy, fill = class)) + geom_violin(colour = NA, show.legend = FALSE) +
  geom_boxplot(width = 0.15, fill = NA, outlier.shape = NA, colour = "#2B2520") +
  scale_fill_manual(values = rep(watercolor_pal()(7), 1)) +
  labs(title = "Violins (mpg data)", x = NULL, y = "Highway mpg")

out <- if (length(commandArgs(TRUE))) commandArgs(TRUE)[1] else "man/figures/any-ggplot.png"
png(out, width = 12, height = 8.2, units = "in", res = 130, type = "cairo")
grid::grid.newpage()
lay <- grid::grid.layout(2, 2)
grid::pushViewport(grid::viewport(layout = lay))
i <- 0
for (p in list(p1, p2, p3, p4)) {
  i <- i + 1
  grid::pushViewport(grid::viewport(layout.pos.row = (i - 1) %/% 2 + 1, layout.pos.col = (i - 1) %% 2 + 1))
  print(watercolor(p, seed = i, theme = theme_paper(base_family = "Baskerville")), newpage = FALSE)
  grid::popViewport()
}
invisible(dev.off())
