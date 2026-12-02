# Figure 1 (leaf 2a, kill leaf). Redraws figures/fig1_leaf2a.png and .pdf from
# report/figdata/fig1_leaf2a.csv. Run from the project folder: Rscript report/figdata/fig1_leaf2a.R
d <- read.csv("report/figdata/fig1_leaf2a.csv")
draw <- function() {
  par(mar = c(4.2, 4.6, 1, 1), cex = 1, ps = 11)
  m <- unique(d$method); pch <- c(19, 2); lty <- c(1, 2); off <- c(-0.6, 0.6)
  plot(NA, xlim = c(-2, 32), ylim = c(-0.2, 4.3), xaxt = "n", las = 1,
       xlab = "Anchors drifted (%)", ylab = "Bias in change in % proficient (pp)")
  axis(1, at = c(0, 10, 20, 30))
  abline(h = 1, lty = 3, col = "grey40"); abline(h = 0, col = "grey70")
  text(24, 1.25, "1 pp threshold", adj = 1, col = "grey30")
  for (i in seq_along(m)) {
    s <- d[d$method == m[i], ]; x <- s$prop + off[i]
    lines(x, s$bias, lty = lty[i]); points(x, s$bias, pch = pch[i])
    arrows(x, s$lo95, x, s$hi95, angle = 90, code = 3, length = 0.03)
  }
  legend("topleft", legend = m, pch = pch, lty = lty, bty = "n")
}
png("figures/fig1_leaf2a.png", width = 6.5, height = 4, units = "in", res = 600); draw(); invisible(dev.off())
pdf("figures/fig1_leaf2a.pdf", width = 6.5, height = 4); draw(); invisible(dev.off())
