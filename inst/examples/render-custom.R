library(watercoxcomb)
png("man/figures/custom.png", width = 900, height = 900, res = 130, type = "cairo")
set.seed(3)
sb <- as.data.frame(datasets::Seatbelts)
sb$month <- cycle(datasets::Seatbelts)
v <- aggregate(cbind(front, rear) ~ month, data = sb, FUN = mean)[, -1]
paper(c(-6.5, 6.5), c(-6.5, 6.5), age = 0.3)
coxcomb_wash(v, scale = 5 / sqrt(max(v)), labels = month.name, start = pi / 2,
             cols = c(front = "#7C98A6", rear = "#C9806A"), glaze = FALSE,
             family = "Snell Roundhand")
splatter(4.6, -4.8, col = "#C9806A", spread = 0.6, n = 20)
dev.off()
