# summarise.R: every number in the paper comes from the files this writes.
here <- function(...) file.path(dirname(sub("--file=", "", grep("--file=", commandArgs(), value = TRUE))), ...)
raw <- rbind(read.csv(here("results", "raw-kill.csv")), read.csv(here("results", "raw-rest.csv")))
k_true <- 2
raw$correct <- raw$k == k_true; raw$under <- raw$k < k_true; raw$over <- raw$k > k_true
key <- unique(raw[, c("cell", "n", "cats", "thr", "method")])
summ <- do.call(rbind, lapply(seq_len(nrow(key)), function(i) {
  d <- merge(raw, key[i, ]); m <- nrow(d); acc <- mean(d$correct)
  data.frame(key[i, ], reps = m, accuracy = acc, mc_se = sqrt(acc * (1 - acc) / m),
             under = mean(d$under), over = mean(d$over), mean_k = mean(d$k))
}))
summ <- summ[order(match(summ$cell, c("R", "A", "B")), summ$method), ]
write.csv(summ, here("results", "summary.csv"), row.names = FALSE)
# paired difference in accuracy, polychoric minus Pearson, per cell (same data sets)
diff <- do.call(rbind, lapply(c("R", "A", "B"), function(cl) {
  a <- raw[raw$cell == cl & raw$method == "polychoric", "correct"]
  b <- raw[raw$cell == cl & raw$method == "pearson", "correct"]
  d <- a - b; se <- sd(d) / sqrt(length(d))
  data.frame(cell = cl, n = raw$n[raw$cell == cl][1], diff = mean(d), se = se,
             lo = mean(d) - 1.96 * se, hi = mean(d) + 1.96 * se)
}))
write.csv(diff, here("results", "diff.csv"), row.names = FALSE)
pp <- aggregate(cbind(poly_warning, empty_category) ~ cell + n, raw[raw$method == "polychoric", ], mean)
write.csv(pp, here("results", "poly-problems.csv"), row.names = FALSE)
fig <- summ[summ$cell %in% c("A", "B"), c("cell", "n", "method", "accuracy", "mc_se")]
fig$lo <- pmax(0, fig$accuracy - 1.96 * fig$mc_se); fig$hi <- pmin(1, fig$accuracy + 1.96 * fig$mc_se)
write.csv(fig, here("figdata", "fig2-accuracy.csv"), row.names = FALSE)
print(summ); print(diff); print(pp)
