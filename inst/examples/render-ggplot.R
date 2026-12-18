library(watercoxcomb)
library(ggplot2)
d <- nightingale
long <- data.frame(
  month  = factor(rep(d$Month, 3), levels = c(month.abb[4:12], month.abb[1:3])),
  period = factor(rep(ifelse(d$Date < as.Date("1855-04-01"),
                             "April 1854 to March 1855", "April 1855 to March 1856"), 3),
                  levels = c("April 1855 to March 1856", "April 1854 to March 1855")),
  cause  = factor(rep(c("Disease", "Wounds", "Other"), each = nrow(d)),
                  levels = c("Disease", "Wounds", "Other")),
  rate   = c(d$Disease.rate, d$Wounds.rate, d$Other.rate)
)
p <- ggplot(long, aes(month, rate, fill = cause)) +
  geom_coxcomb_watercolor(start = pi, family = "Snell Roundhand") +
  facet_wrap(~period) +
  scale_fill_watercolor(name = NULL, outline = "Other") +
  labs(title = "Diagram of the Causes of Mortality in the Army in the East") +
  theme_watercolor(base_family = "Snell Roundhand")
ggsave("man/figures/ggplot.png", p, width = 12, height = 6.5, dpi = 130)
