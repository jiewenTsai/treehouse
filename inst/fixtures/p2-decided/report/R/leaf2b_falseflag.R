# Leaf 2b. False-flag rate of purification when no anchor drifts. Run 2026-12-01.
source("R/sim_lib.R"); set.seed(20261201)
cells <- data.frame(cell = c("K20_n2000", "K10_n1000"), K = c(20, 10), prop = 0, se = c(0.07, 0.10))
reps <- run_cells(cells, 400)
write.csv(reps, "estimates/leaf2b_reps.csv", row.names = FALSE)
s <- summarise_cells(reps)
s$ff_lo95 <- round(s$false_flag_rate - 1.96 * sqrt(s$false_flag_rate * (1 - s$false_flag_rate) / (s$K * s$reps)), 4)
s$ff_hi95 <- round(s$false_flag_rate + 1.96 * sqrt(s$false_flag_rate * (1 - s$false_flag_rate) / (s$K * s$reps)), 4)
write.csv(s, "tables/leaf2b_summary.csv", row.names = FALSE)
