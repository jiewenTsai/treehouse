# CHECKS: report v1.0 (2026-12-01)
Fixture: fictional project for treehouse tests. No real data, papers or people.

Checks fixed with the thresholds on 2026-11-11 (plan.md, tree). A failed check voids the run.

| Check | Leaves | Rule | Result | File, field | State |
|-------|--------|------|--------|-------------|-------|
| Parent replicated | all | cell R accuracy within .05 of the parent's Table 2 (Pearson .97, polychoric .98) | Pearson 1.00, polychoric 1.00 | results/summary.csv, cell R, accuracy | pass |
| Runs completed | all | every data set gives a retained count for both methods | 300 data sets, 600 counts, 0 missing | results/raw-kill.csv, raw-rest.csv, k | pass |
| Truth recovered in an easy cell | 2a, 2b | both methods >= .95 correct in cell B | 1.00 and 1.00 | results/summary.csv, cell B, accuracy | pass |
| Polychoric problems counted, not dropped | 3a | warnings and empty categories kept in the data | 3 of 200 data sets in cell A (.015); 0 in R and B | results/poly-problems.csv | pass |

No check was added after a run. No REREAD of a check.
