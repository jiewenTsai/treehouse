# Leaf 2a (KILL LEAF). Purification vs truth, 20 anchors, n = 2000 per year,
# drift share 10/20/30%, plus the easy cell 0% as a check. Run 2026-11-29.
source("R/sim_lib.R"); set.seed(20261129)
cells <- data.frame(cell = c("p00", "p10", "p20", "p30"), K = 20,
                    prop = c(0, .1, .2, .3), se = 0.07)
reps <- run_cells(cells, 400)
write.csv(reps, "estimates/leaf2a_reps.csv", row.names = FALSE)
write.csv(summarise_cells(reps), "tables/leaf2a_summary.csv", row.names = FALSE)
