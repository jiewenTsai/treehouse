# Fictional FSA-7 item difficulty estimates, years 1 and 2, 20 anchors (for leaf 3a).
# Made 2026-11-27. No real data: values are simulated.
set.seed(20261127)
K <- 20; b <- round(rnorm(K), 3); drift <- c(-0.42, -0.31, 0, 0.18, rep(0, K - 4))
d <- data.frame(item = sprintf("A%02d", 1:K),
                b_y1 = round(b + rnorm(K, 0, 0.07), 3),
                b_y2 = round(b - 0.15 + drift + rnorm(K, 0, 0.07), 3),
                se_y1 = 0.07, se_y2 = 0.07)
write.csv(d, "data/fsa7_anchor_estimates.csv", row.names = FALSE)
