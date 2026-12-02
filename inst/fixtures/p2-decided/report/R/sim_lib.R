# sim_lib.R  shared functions for leaves 2a, 2b, 2c, 2d (report v0.3)
# Fictional FSA-7 linking simulation. Rasch item difficulties, mean-mean linking.
# One replication: K anchors, a share `prop` drift (easier in year 2) by |N(dmean, dsd)| logits.
# Item estimate error se (0.07 ~ n = 2000 per year; 0.10 ~ n = 1000).
# True year-2 shift c = 0.15 logits; proficiency cut 0.6 on the year-1 scale.
pct_prof_gain <- function(cx, cut = 0.6) 100 * (pnorm(cx - cut) - pnorm(-cut))

purify <- function(diff, thr = 0.3, max_iter = 10) {
  keep <- rep(TRUE, length(diff)); it <- 0
  for (i in seq_len(max_iter)) {
    it <- i; cc <- mean(diff[keep]); nk <- abs(diff - cc) <= thr
    if (all(nk == keep)) break
    keep <- nk
  }
  list(keep = keep, iter = it, converged = it < max_iter)
}

one_rep <- function(K, prop, dmean = 0.35, dsd = 0.2, se = 0.07, c = 0.15, thr = 0.3) {
  b <- rnorm(K); nd <- round(K * prop); drift <- numeric(K)
  if (nd > 0) drift[seq_len(nd)] <- -abs(rnorm(nd, dmean, dsd))
  b1 <- b + rnorm(K, 0, se); b2 <- b - c + drift + rnorm(K, 0, se)
  diff <- b1 - b2
  c_fixed <- mean(diff); pu <- purify(diff, thr); c_purif <- mean(diff[pu$keep])
  truth <- pct_prof_gain(c)
  c(bias_fixed = pct_prof_gain(c_fixed) - truth,
    bias_purif = pct_prof_gain(c_purif) - truth,
    n_removed = sum(!pu$keep),
    n_removed_clean = sum(!pu$keep & drift == 0),
    n_drifted = nd, iter = pu$iter, converged = pu$converged)
}

run_cells <- function(cells, reps) {
  out <- lapply(seq_len(nrow(cells)), function(i) {
    r <- t(replicate(reps, do.call(one_rep, as.list(cells[i, c("K", "prop", "se")]))))
    data.frame(cell = cells$cell[i], K = cells$K[i], prop = cells$prop[i], se = cells$se[i],
               rep = seq_len(reps), round(r, 4))
  })
  do.call(rbind, out)
}

summarise_cells <- function(reps) {
  do.call(rbind, lapply(split(reps, reps$cell), function(d) {
    n <- nrow(d); f <- function(x) c(mean(x), sd(x) / sqrt(n))
    a <- f(d$bias_fixed); p <- f(d$bias_purif)
    data.frame(cell = d$cell[1], K = d$K[1], prop = d$prop[1], se = d$se[1], reps = n,
               failed_runs = sum(d$converged == 0),
               bias_fixed = round(a[1], 3), mcse_fixed = round(a[2], 3),
               bias_purif = round(p[1], 3), mcse_purif = round(p[2], 3),
               lo95_purif = round(p[1] - 1.96 * p[2], 3), hi95_purif = round(p[1] + 1.96 * p[2], 3),
               false_flag_rate = round(sum(d$n_removed_clean) / sum(d$K - d$n_drifted), 4))
  }))
}
