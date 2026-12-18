library(watercoxcomb)
args <- commandArgs(TRUE)
out <- if (length(args)) args[1] else "man/figures/nightingale.png"
fam <- if (length(args) > 1) args[2] else "Snell Roundhand"
png(out, width = 16 * 110, height = 11 * 110, res = 130, type = "cairo")
nightingale_wash(family = fam)
dev.off()
