library(watercoxcomb)
png("man/figures/custom.png", width = 900, height = 900, res = 130, type = "cairo")
set.seed(3)
sb <- as.data.frame(datasets::Seatbelts)
sb$month <- cycle(datasets::Seatbelts)
v <- aggregate(cbind(front, rear) ~ month, data = sb, FUN = mean)[, -1]
paper(c(-6.5, 6.5), c(-6.5, 6.5), vignette = 0.3)
coxcomb_wash(v, scale = 5 / sqrt(max(v)), labels = month.name, start = pi / 2,
             cols = c(front = "#86A3A2", rear = "#D7826B"),
             family = "Snell Roundhand")
dev.off()
