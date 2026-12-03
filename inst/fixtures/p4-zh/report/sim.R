# sim.R: parallel analysis on Pearson vs polychoric correlations, ordinal items.
# Fixture: fictional project for treehouse tests. No real data, papers or people.
# Usage: Rscript sim.R kill   (cell R = parent replication, cell A = kill leaf)
#        Rscript sim.R rest   (cell B)
suppressPackageStartupMessages(library(psych))
args <- commandArgs(trailingOnly = TRUE); part <- if (length(args)) args[1] else "kill"
here <- function(...) file.path(dirname(sub("--file=", "", grep("--file=", commandArgs(), value = TRUE))), ...)

cells <- data.frame(
  cell = c("R", "A", "B"), n = c(500, 100, 300), cats = c(5, 4, 4),
  thr  = c("symmetric", "skewed", "skewed"), reps = c(50, 200, 50),
  seed = c(20261115, 20261116, 20261120))
cells <- if (part == "kill") cells[1:2, ] else cells[3, ]
p <- 8; k_true <- 2; lambda <- 0.55; phi <- 0.3; n_ref <- 100
thresholds <- list(symmetric = qnorm(c(.10, .30, .70, .90)),   # 5 categories
                   skewed    = qnorm(c(.50, .80, .95)))        # 4 categories
L <- matrix(0, p, 2); L[1:4, 1] <- lambda; L[5:8, 2] <- lambda
Phi <- matrix(c(1, phi, phi, 1), 2); Sigma <- L %*% Phi %*% t(L); diag(Sigma) <- 1

n_retained <- function(obs, ref) { k <- 0; for (j in seq_along(obs)) { if (obs[j] > ref[j]) k <- k + 1 else break }; k }

out <- list()
for (i in seq_len(nrow(cells))) {
  cl <- cells[i, ]; set.seed(cl$seed); tau <- thresholds[[cl$thr]]
  # reference eigenvalues: 95th percentile from n_ref random normal data sets of the same n and p
  ref <- apply(replicate(n_ref, eigen(cor(matrix(rnorm(cl$n * p), cl$n)), only.values = TRUE)$values), 1, quantile, .95)
  for (r in seq_len(cl$reps)) {
    z <- MASS::mvrnorm(cl$n, rep(0, p), Sigma)
    x <- apply(z, 2, function(v) findInterval(v, tau) + 1)
    empty <- any(apply(x, 2, function(v) length(unique(v)) < cl$cats))
    k_pear <- n_retained(eigen(cor(x), only.values = TRUE)$values, ref)
    warn <- FALSE
    pc <- withCallingHandlers(polychoric(x, correct = 0)$rho,
                              warning = function(w) { warn <<- TRUE; invokeRestart("muffleWarning") })
    k_poly <- n_retained(eigen(pc, only.values = TRUE)$values, ref)
    out[[length(out) + 1]] <- data.frame(cell = cl$cell, n = cl$n, cats = cl$cats, thr = cl$thr, rep = r,
      method = c("pearson", "polychoric"), k = c(k_pear, k_poly),
      poly_warning = c(NA, warn), empty_category = empty)
  }
}
res <- do.call(rbind, out)
write.csv(res, here("results", paste0("raw-", part, ".csv")), row.names = FALSE)
cat("wrote ", nrow(res), " rows to results/raw-", part, ".csv\n", sep = "")
