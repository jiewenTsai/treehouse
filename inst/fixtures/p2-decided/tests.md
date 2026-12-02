tests.md  v2  2026-11-26  paper: fsa7-drift  parent: Okafor & Lindqvist, 2018
Fixture: fictional project for treehouse tests. No real data, papers or people.

Gate | ID  | Test | Object tested | Status | Evidence file
1    | K1  | Kill condition | plan.md tree, leaf 2a and its ghost row | pass | plan.md 3, 4; log.md 2026-11-25
1    | S0  | Day One Answer | plan.md TOP | pass | plan.md 3
1    | S1  | Parent | plan.md 1 | pass | plan.md 1
1    | S2  | Diff | plan.md 1 | pass | plan.md 1
1    | S5  | What the parent covers | parent Tables 1 and 3 | pass | plan.md 2
1    | S22 | Hypothesis tree | plan.md 3 | pass | plan.md 3 (failed 2026-11-25, Quantities; pass 2026-11-26)
1    | F1  | Fit | Fictional Measurement Review, Brennholt & Asante (2024) | pass | plan.md 1, 6
1    | T2, T3 | Targets: OLD row | targets table, OLD | pass | parent p. 214
1    | T6  | Targets: HARM shown by a named leaf | targets table, HARM (leaf 1a) | pass | plan.md 6
2    | K2  | Kill leaf first | report/tables/leaf2a_summary.csv, log.md | not run |
2    | K3  | Real data | leaf 3a, report/data/fsa7_anchor_estimates.csv | not run |
2    | C1  | Claims rows have source and status | plan.md claims table | not run |
2    | C2  | Verified claims have check files | report/CHECKS.md | not run |
2    | M1  | Identification | report/CHECKS.md | not run |
2    | M2  | Estimation | report/CHECKS.md (purification convergence) | not run |
2    | M3  | Recovery | report/estimates/*_reps.csv | not run |
2    | M5  | Replication | parent Table 3 vs leaf 3a check | not run |
2    | M6  | Side by side | Figure 1, Tables 2, 6, 7 | not run |
2    | M7  | Where NEW loses | 2a 30% cell, 2c | not run |
3    | S19 | Template profile | plan.md template profile | not run |
3    | D20 | Tree and objects | report/, report/figdata/, figures/ | not run |
3    | D21 | Labels and verdicts | plan.md pyramid | not run |
4    | D1  | Numbers | paper/ | not run |
4    | D2  | Consistency | paper/ | not run |
4    | D3  | One name per object | paper/, plan.md terms | not run |
4    | D11 | Length | paper/, template profile | not run |
4    | D14 | Evidence distance | paper/ | not run |
4    | D18 | No text-location references | paper/ | not run |
4    | D22 | Zones | paper/ | not run |
4    | C3  | No unverified claim | paper/, plan.md claims | not run |
4    | C5  | References match Crossref | paper/ | not run |
4    | T1-T6 | Targets on new text | paper/, plan.md targets | not run |
5    | R1  | Reproducible | report/, reproduction package | not run |
5    | R2  | Format | paper/ | not run |
5    | R3  | Cover letter | paper/ | not run |
5    | R4  | Statements | paper/ | not run |
