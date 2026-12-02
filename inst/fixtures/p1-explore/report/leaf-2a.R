# leaf-2a.R  Leaf 2a: coefficient alpha vs ordinal omega, 6-item RMS-4 short form, fall data.
# Writes report/leaf-2a-omega-alpha.csv and prints the checks for CHECKS.md.
suppressMessages({library(lavaan); library(psych)})
set.seed(20261202)
d <- read.csv("data-fall.csv")
items <- paste0("sf", 1:6)
X <- d[, items]
alpha_raw <- function(x) { k <- ncol(x); k / (k - 1) * (1 - sum(apply(x, 2, var)) / var(rowSums(x))) }
omega_ord <- function(x) {
  r <- suppressWarnings(polychoric(x, correct = 0)$rho)
  l <- as.numeric(fa(r, nfactors = 1, fm = "minres", n.obs = nrow(x))$loadings)
  sum(l)^2 / (sum(l)^2 + sum(1 - l^2))
}
# Check 1: alpha replicates the parent (.82 +/- .02)
a <- alpha_raw(X)
# Check 2: polychoric matrix positive definite
ev <- eigen(polychoric(X, correct = 0)$rho)$values
# Check 3: one-factor ordinal CFA (WLSMV) converges, no negative residual variance
fit <- cfa(paste("f =~", paste(items, collapse = " + ")), data = X, ordered = items, estimator = "WLSMV")
conv <- lavInspect(fit, "converged")
lam <- inspect(fit, "std")$lambda[, 1]
o_cfa <- sum(lam)^2 / (sum(lam)^2 + sum(1 - lam^2))
o <- omega_ord(X)
B <- 2000
bt <- t(replicate(B, { i <- sample(nrow(X), replace = TRUE); c(alpha_raw(X[i, ]), omega_ord(X[i, ])) }))
diffs <- bt[, 2] - bt[, 1]
ci <- function(v) quantile(v, c(.025, .975))
res <- data.frame(
  quantity = c("alpha", "omega_ordinal", "omega_minus_alpha"),
  estimate = round(c(a, o, o - a), 3),
  ci_low = round(c(ci(bt[, 1])[1], ci(bt[, 2])[1], ci(diffs)[1]), 3),
  ci_high = round(c(ci(bt[, 1])[2], ci(bt[, 2])[2], ci(diffs)[2]), 3),
  n = nrow(X), boot_reps = B)
write.csv(res, "leaf-2a-omega-alpha.csv", row.names = FALSE)
print(res)
cat("check1 alpha", round(a, 3), "parent .82, within .02:", abs(a - .82) <= .02, "\n")
cat("check2 min eigenvalue", round(min(ev), 3), "\n")
cat("check3 converged", conv, "; min residual var", round(min(1 - lam^2), 3),
    "; omega from WLSMV loadings", round(o_cfa, 3), "\n")
