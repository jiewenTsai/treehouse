# Derived values and formulas (report v1.0)
- correct = (k == 2); under = (k < 2); over = (k > 2), per data set and method (summarise.R)
- accuracy = mean(correct) over replications; mc_se = sqrt(accuracy (1 - accuracy) / reps)
- diff (leaf 2a, 2b) = mean(correct_polychoric - correct_pearson), paired on the same data sets;
  se = sd(d) / sqrt(reps); 95% interval = diff +/- 1.96 se            -> results/diff.csv
- Figure 2 interval = accuracy +/- 1.96 mc_se, clipped to [0, 1]       -> figdata/fig2-accuracy.csv
- Reference eigenvalues: 95th percentile over 100 random normal data sets of the same n and p,
  computed once per cell; factors kept until the first observed eigenvalue below its reference.

| Leaf | Value | File, field |
|------|-------|-------------|
| 1a | Pearson accuracy, cell A = .695 (95% CI .631 to .759) | results/summary.csv, A/pearson, accuracy, mc_se |
| 1b | Pearson under = .305, over = .000, cell A; 0 and 0 in cell B | results/summary.csv, under, over |
| 2a | diff = .150 (95% CI .097 to .203), cell A | results/diff.csv, A |
| 2b | diff = .000, cell B (both 1.00) | results/diff.csv, B |
| 3a | polychoric warnings = .015, cell A | results/poly-problems.csv, A, poly_warning |

REREAD named: 2026-12-01, top narrowed after leaf 2b (no difference at n = 300); log.md and plan.md Answer.
