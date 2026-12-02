# CHECKS  report v0.3 (not frozen)
Fixture: fictional project for treehouse tests. No real data, papers or people.

Design table: design.csv. Derived values: derived.csv.
Replication of the parent (Table 3, c = 0.142 logits): not yet run; it is the check of leaf 3a (todo).

| Leaf | Check | Result | File | Run |
|------|-------|--------|------|-----|
| 2a | bias within ±0.2 pp at 0% drift, both methods | pass: 0.018 (fixed), 0.026 (purif) | tables/leaf2a_summary.csv, cell p00 | 2026-11-29 |
| 2a | purification converges in 10 iterations | pass: 1600 of 1600 reps (failed_runs 0) | estimates/leaf2a_reps.csv | 2026-11-29 |
| 2b | all replications complete | pass: 800 of 800 | estimates/leaf2b_reps.csv | 2026-12-01 |
| 2c | bias within ±0.2 pp at 0% drift | pass: -0.014 (purif) | tables/leaf2c_summary.csv, cell K10_p00 | 2026-12-02 |
| 2c | purification converges | pass: 800 of 800 | estimates/leaf2c_reps.csv | 2026-12-02 |

| Leaf | Threshold | Result | Reading |
|------|-----------|--------|---------|
| 2a (kill) | NEW bias > 1 pp in any cell | 10%: 0.29 [0.21, 0.38]; 20%: 0.66 [0.55, 0.76]; 30%: 1.08 [0.95, 1.20] | passed at 10, 20%; inconclusive at 30%. REREAD 2026-11-30: qualifier "at most a fifth of the anchors" added after the run |
| 2b | false-flag rate > 5% | 0.27% [0.16, 0.38] (K 20); 2.4% [2.0, 2.9] (K 10) | passed |
| 2c | NEW bias > 1 pp | 1.13 [0.92, 1.35] | inconclusive |

Void runs: none. Leaves not yet run: 1a, 1b, 3a (todo); 2d (running); 3b dropped.
Note: the fixed-set columns of leaf2a_summary.csv are the same run that will be read for leaf 1a; 1a has not been read.
