# Leaf 2c. Short anchor set: 10 anchors, n = 1000 per year, 20% drift. Run 2026-12-02.
source("R/sim_lib.R"); set.seed(20261202)
cells <- data.frame(cell = c("K10_p00", "K10_p20"), K = 10, prop = c(0, .2), se = 0.10)
reps <- run_cells(cells, 400)
write.csv(reps, "estimates/leaf2c_reps.csv", row.names = FALSE)
write.csv(summarise_cells(reps), "tables/leaf2c_summary.csv", row.names = FALSE)
