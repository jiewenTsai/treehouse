# gates-report: pa-ordinal   Gate 4 (draft) and target tests   2026-12-03
Fixture: fictional project for treehouse tests. No real data, papers or people.
Run by mentor-testing 0.2.1 in a fresh chat with only the project files. Draft: paper/main.qmd and its parts. Report: v1.0.

```
Gate 4: NOT CLEAR          tests.md v2
Passed : D1, D2, D3, D11, D14, D22, C3, T1-T6
Failed : D18 report.qmd, Results, sentence 2: "As noted in the Method section, cell R served as the replication"
         is a text-location reference  -> change: that sentence in paper/report.qmd; can it name cell R without pointing back?
N/A    : C5 (fixture: the one reference is fictional and has no Crossref record)
Advisory: D4 author: "dots read fine alone; keep"   L1 outsider asked "what n is small enough?"; author: "the rule says near 100; leave it"
Next   : delete the location phrase in paper/report.qmd, then rerun D18 and the Gate 4 tests the edit touches
```

| ID | Result | Evidence |
|----|--------|----------|
| D1 Numbers | pass | 69.5, 84.5, 30.5, 15.0 (9.7 to 20.3), 1.5, .97/.98 -> report/results/summary.csv, diff.csv, poly-problems.csv; parent Table 2 (claims table) |
| D2 Consistency | pass | 69.5% and 84.5% match in abstract, Results and Table 2 (.695, .845) |
| D3 One name per object | pass | "Pearson parallel analysis", "polychoric parallel analysis", cells R/A/B match plan.md terms; "PA" only in Figure 2 legend, as listed |
| D11 Length (words, template profile) | pass | Abstract 68/60 (+13%); Introduction 114/110 (+4%); Method 132/120 (+10%); Results 120/110 (+9%); Discussion 104/100 (+4%) |
| D14 Evidence distance | pass | each Results claim cites Table 1, Table 2 or Figure 2 in the same sentence |
| D18 No text-location references | fail | paper/report.qmd: "As noted in the Method section" |
| D22 Zones | pass | Method states no result; Results stop at verdicts; Discussion promises only the rule |
| C3 No unverified claim | pass | every claim in the draft is a verified row of the claims table |
| C5 Crossref | not applicable | fixture: fictional reference |
| T1-T6 on new text | pass | one target (OLD, "recommended"), row verified at p. 112; wording matches scope ("for ordinal items"); no grouping; no prevalence words; HARM shown by leaf 1a (passed) |

Cold read: paper/coldread-report.md (no 阻擋; one 需要作者回答 question on eigenvalue type, text-level).
