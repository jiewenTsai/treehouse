tests.md  v2  2026-11-12  paper: pa-ordinal  parent: Marsh-Ito & Delgado, 2020
Fixture: fictional project for treehouse tests. No real data, papers or people.

Gate | ID  | Test | Object tested | Status | Evidence file
1    | K1  | Kill condition | plan.md tree, leaf 2a and its ghost row | pass | plan.md
1    | S0  | Day One Answer | plan.md TOP | pass | plan.md
1    | S1  | Parent | plan.md section 1 | pass | plan.md
1    | S2  | Diff | plan.md section 1, rule form | pass | plan.md
1    | S5  | What the parent covers | parent Table 1 and Table 2 | pass | plan.md section 2
1    | S22 | Hypothesis tree | plan.md tree, quantities, design | pass | plan.md
1    | F1  | Fit | Fictional Methods Letters, Fennimore-Tal & Quist (2025) | pass | plan.md section 1
1    | T2, T3 | Targets: OLD row | targets table, parent p. 112 | pass | plan.md section 6
1    | T6  | Targets: HARM shown by leaf 1a | targets table | pass | plan.md section 6
2    | K2  | Kill leaf first | report/results/raw-kill.csv, log.md 2026-11-15 | pass | report/VERSION, log.md
2    | K3  | Real data | - | not applicable: research letter, K3 advisory for a short note (NOTE 2026-12-01) | log.md
2    | C1  | Claims rows have source and status | plan.md claims | pass | plan.md
2    | C2  | Verified claims have check files | plan.md claims | pass | report/CHECKS.md, report/results/
2    | M1  | Identification | - | not applicable: compares existing methods | -
2    | M2  | Estimation | polychoric estimation, cell A | pass | report/results/poly-problems.csv
2    | M3  | Recovery | cells R, A, B; failed runs counted | pass | report/results/summary.csv, report/CHECKS.md
2    | M5  | Replication | cell R vs parent Table 2, tolerance .05 | pass | report/CHECKS.md
2    | M6  | Side by side | Table 2, same data sets | pass | report/results/summary.csv
2    | M7  | Where NEW loses | cell B: no better (diff 0) | pass | report/results/diff.csv
3    | S19 | Template profile | plan.md template profile | pass | plan.md
3    | D20 | Tree and objects | Figures 1-2, Tables 1-2; figures/, report/figdata/ | pass | figures/, report/figdata/
3    | D21 | Labels and verdicts | plan.md pyramid | pass | plan.md
4    | D1  | Numbers | paper/*.qmd | pass | paper/gates-report.md
4    | D2  | Consistency | abstract, Table 2, Results | pass | paper/gates-report.md
4    | D3  | One name per object | paper/*.qmd vs terms | pass | paper/gates-report.md
4    | D11 | Length | paper/*.qmd vs template profile | pass | paper/gates-report.md
4    | D14 | Evidence distance | paper/report.qmd | pass | paper/gates-report.md
4    | D18 | No text-location references | paper/report.qmd | fail | paper/gates-report.md
4    | D22 | Zones | paper/*.qmd | pass | paper/gates-report.md
4    | C3  | No unverified claim | paper/*.qmd | pass | paper/gates-report.md
4    | C5  | Crossref | paper/references.bib | not applicable: fixture, fictional reference | paper/gates-report.md
4    | T1-T6 | Targets on new text | paper/setup.qmd, main.qmd abstract | pass | paper/gates-report.md
5    | G5.1 | Reproducible | report/reproduce.R | not run |
5    | G5.2 | Format | journal guidelines | not run |
5    | G5.3 | Cover letter | - | not run |
5    | G5.4 | Statements | - | not run |
