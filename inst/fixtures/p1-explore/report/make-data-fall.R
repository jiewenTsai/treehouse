# make-data-fall.R  Fixture: simulated stand-in for the fall RMS-4 administration.
# No real data. Writes report/data-fall.csv (n = 412, 6 short-form items + 18-item rest score).
set.seed(20261201)
n <- 412
theta <- rnorm(n)
lam <- c(0.75, 0.71, 0.77, 0.69, 0.73, 0.67,          # short-form items (long-form 2, 5, 9, 13, 18, 22)
         runif(18, 0.50, 0.72))                         # other 18 items
tau <- c(-1.6, -0.9, -0.1)                              # skewed: many children pick the top categories
item <- function(l) {
  ystar <- l * theta + sqrt(1 - l^2) * rnorm(n)
  findInterval(ystar, tau) + 1                          # 1..4
}
X <- sapply(lam, item)
d <- data.frame(id = sprintf("F%03d", 1:n),
                school = sample(c("A", "B"), n, replace = TRUE),
                X[, 1:6], lf_rest18 = rowSums(X[, 7:24]))
names(d)[3:8] <- paste0("sf", 1:6)
write.csv(d, "data-fall.csv", row.names = FALSE)
