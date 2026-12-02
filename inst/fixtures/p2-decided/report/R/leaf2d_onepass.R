# Leaf 2d. Iterative purification vs one-pass screening (flag once, relink once),
# 20 anchors, n = 2000, drift 10/20%. Started 2026-12-03; output not yet written.
source("R/sim_lib.R"); set.seed(20261203)
one_pass <- function(diff, thr = 0.3) abs(diff - mean(diff)) <= thr
# ... writes estimates/leaf2d_reps.csv and tables/leaf2d_summary.csv when done
