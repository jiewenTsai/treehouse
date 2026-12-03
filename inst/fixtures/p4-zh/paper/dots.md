# dots: pa-ordinal   (phase 2, 2026-12-02; from the frozen pyramid)
Fixture: fictional project for treehouse tests. No real data, papers or people.
One dot per paragraph: the opening sentence, then its dash (report file and field, or a reference).

## Introduction (no heading)
- Researchers who build short scales with four response options often check how many factors to keep with parallel analysis.
  dash: @marshito2020 p. 112 (OLD, targets row); plan.md section 2 (parent's cells)

## Method
- We simulated eight items from a two-factor model with loadings of .55 and a factor correlation of .30, the parent's levels.
  dash: report/sim.R (cells, design); report/derived.md (reference eigenvalues); Figure 1 (figures/fig1-design.mmd)

## Results
- With 100 cases, Pearson parallel analysis kept too few factors in 30.5% of data sets, and polychoric parallel analysis did better; with 300 cases both were always right.
  dash: report/results/summary.csv (accuracy, under); report/results/diff.csv (A, B); report/results/poly-problems.csv; report/CHECKS.md (replication)

## Discussion
- We found that the Pearson rule loses accuracy with four skewed categories and 100 cases, and that it loses it in one direction: too few factors.
  dash: report/results/summary.csv (A: under .305, over .000); plan.md citable rule

## Abstract (written last)
- Pearson-based parallel analysis is recommended for ordinal items.
  dash: @marshito2020 p. 112; report/results/summary.csv
