# plan: pa-ordinal
Fixture: fictional project for treehouse tests. No real data, papers or people.
Author: Fixture Author, quantitative methods, doctoral student      Target readers: applied researchers who build short ordinal scales
Working title: Parallel analysis with four-point items and small samples: Pearson or polychoric?
Target journal: Fictional Methods Letters (research letter)
Writing language: en
Status: active
Answer: With four skewed categories, polychoric parallel analysis keeps the right number of factors more often than Pearson parallel analysis at n = 100; by n = 300 the two agree. (verdict: found at n = 100, no difference at n = 300; REREAD 2026-12-01)
Phase: 2 form   since 2026-12-02   day 2 of 1 (extended to 2026-12-03, DECISION 2026-12-03)
Decision point: GO on 2026-11-15
Plan version: v2 on 2026-12-01   mentor 8.1.0
Frozen: tree 2026-11-12 / report 2026-12-01 (v1.0) / pyramid 2026-12-01

| Gate      | State   | Date |
|-----------|---------|------|
| 1 Framing | pass    | 2026-11-12 |
| Decision  | GO      | 2026-11-15 |
| 2 Report  | pass    | 2026-12-01 |
| 3 Pyramid | pass    | 2026-12-01 |
| 4 Draft   | fail (D18) | 2026-12-03 |
| 5 Release | not run |      |

Blocking tests: 28 pass / 1 fail / 4 not run (3 not applicable)   tests.md v2

## Phase 1: explore

### Candidate trees (prior x evidence)
| Tree | Top (one line) | Kill leaf | P at T0 | Evidence that moved it | P now |
|------|----------------|-----------|---------|------------------------|-------|
| A    | Polychoric PA keeps the right number of factors more often than Pearson PA with 4-point items and n 100-300 | 2a: accuracy difference at n = 100 | .50 | parent read: its cells stop at n = 250 with 5 symmetric categories (+); author: "the small-n case is what bothers me" (+) | .65 |
| B    | Pearson PA is good enough; the harm is small | 1a: Pearson accuracy at n = 100 | .30 | parent's agreement holds only where it ran (-) | .25 |
| C    | Polychoric PA breaks at small n (estimation fails) | 3a: polychoric warnings at n = 100 | .20 | no evidence; author's doubt kept as low confidence on sub-claim 3 | .10 |

### 1. Parent and diff
Parent: Marsh-Ito & Delgado (2020), Fictional Methods Quarterly 14(2), 101-118
Template paper: Fennimore-Tal & Quist (2025), Fictional Methods Letters 9, 33-38 (simulation research letter)
Core papers (five at most): Quillfeather (2017), polychoric estimation at small n, role: dependency
Neighbour trees (template + up to 4, same shape, target journal): Fennimore-Tal & Quist (2025): top "MAP keeps too few factors with 3-point items at n < 200" / kill leaf MAP accuracy at n = 100 / object one accuracy figure. Ostergaard-Penn (2024): top "omega from polychoric beats alpha for skewed items" / kill leaf bias at n = 150 / object one table.
Paper type: method property (shape: comparison)

Diff (rule form): Marsh-Ito & Delgado (2020) recommend Pearson-based parallel analysis for factor retention with ordinal items. Under four skewed categories and n of 100 to 300, Pearson-based parallel analysis keeps too few factors. Polychoric-based parallel analysis avoids it.
- C (rule form only): four-point items with skewed thresholds, n = 100 to 300
- TASK: deciding how many factors to keep for a short ordinal scale
- OLD: parallel analysis on Pearson correlations
- NEW: parallel analysis on polychoric correlations
- HARM: too few factors kept, so two constructs are merged into one scale (in units of factors kept: share of data sets with the wrong count)

### 2. What the parent covers (read the parent first)
Parent's design table: Table 1 (p. 105)       Result table to redo: Table 2, row n = 500, loading .55, 2 factors (Pearson .97, polychoric .98)
What NEW adds to it: four categories with skewed thresholds; n = 100 and 300 (parent: five symmetric categories, n = 250, 500, 1000)
OLD in the parent's words: "we recommend Pearson-based parallel analysis for ordinal items, which is simpler and as accurate" (p. 112, Discussion)   status: verified
HARM: shown by us, leaf 1a

### 3. Hypothesis tree
TOP (question -> Day One Answer): Does the parent's Pearson rule hold for short skewed ordinal scales? -> With four skewed categories and n of 100 to 300, polychoric parallel analysis keeps the right number of factors more often than Pearson parallel analysis. (rewritten 2026-12-01, REREAD: see Answer)
Logic check: if Pearson PA errs (1), polychoric PA does better (2) and polychoric PA can be estimated (3), the top holds; if any fails, it falls.

1 Pearson PA keeps the wrong number of factors with skewed 4-point items at small n   confidence: high
  1a test: Pearson PA accuracy, cell A (n = 100)
     kill if: accuracy >= .90 in cell A         source: convention named as such (.90 accuracy)
     checks: parent replicated in cell R within .05; all runs complete
     object: Table 2
  1b test: direction of Pearson PA errors (under vs over), cells A and B
     kill if: none (describe only)                 source: -
     checks: as 1a
     object: Table 2
2 Polychoric PA keeps the right number more often than Pearson PA   confidence: low
  2a test: paired accuracy difference (polychoric - Pearson), cell A
     kill if: direction: 95% interval of the difference at or below 0; inconclusive if it contains 0   source: smallest change a reader would act on (any gain; direction-only, card 21)
     checks: parent replicated in cell R within .05; all runs complete; both methods >= .95 in an easy cell (B)
     object: Figure 2                                      KILL LEAF
  2b test: paired accuracy difference, cell B (n = 300)
     kill if: none (describe only)                 source: -
     checks: as 2a
     object: Figure 2
3 Polychoric PA can be estimated at n = 100                confidence: medium
  3a test: share of data sets with polychoric warnings or empty categories, cell A
     kill if: share > .10                       source: convention named as such
     checks: warnings counted, not dropped
     object: Table 2

Quantities (name, definition, units): accuracy = share of data sets where exactly 2 factors are kept (proportion); difference = paired mean of correct(polychoric) - correct(Pearson) (proportion); warning share = share of data sets with a polychoric warning (proportion)
Negligible range (when the top claims absence or agreement): not needed (top claims a direction)
Precision: 200 replications in cell A give an MC SE of about .03 against an expected distance of about .10 from zero; 50 replications in cells R and B (checks and a described leaf)
Order: 2a (kill) first; then 2b (low), 3a (medium), 1a, 1b (high)

Design: two-factor model, 8 items, loadings .55, factor correlation .30 (parent's Table 1 levels) / cells R (n 500, 5 symmetric categories, replication), A (n 100, 4 skewed: cumulative .50, .80, .95), B (n 300, 4 skewed) / methods: Pearson PA (baseline, the parent's rule) and polychoric PA, same reference eigenvalues (95th percentile, 100 random normal data sets), same data sets / outcome: factors kept vs 2 (correct, under, over) / replications 50, 200, 50 / failed runs: counted, none dropped

### 4. Ghost deck
| Leaf | Caption, numbers blank | Kill if | If it fails, the paper becomes | If inconclusive, the paper claims |
|------|------------------------|----------------|--------------------------------|-----------------------------------|
| 1a | Pearson PA kept 2 factors in __% of data sets at n = 100 | accuracy >= .90 kills | a note that the parent's rule extends to small n (no HARM) | Pearson PA accuracy is uncertain at n = 100; no rule |
| 1b | Pearson PA errors were __% under, __% over | none | - (described) | - |
| 2a | Polychoric PA kept 2 factors __ points more often (95% CI __ to __) | interval <= 0 kills | the rule flips: keep Pearson PA; a technical note | no difference shown at n = 100; report both, no rule |
| 2b | At n = 300 the difference was __ | none | - (described; narrows the top if 0) | - |
| 3a | Polychoric estimation warned in __% of data sets at n = 100 | > .10 kills | the rule carries a caveat: polychoric PA only with n >= 300 | the rule adds "check estimation warnings" |

### 5. The rule
Rule: if items have four skewed categories and n is near 100, applied researchers should run parallel analysis on polychoric correlations instead of Pearson correlations.
Supporting purposes (0-2): none

### 6. Fit and targets
Fit: target journal published this type: Fennimore-Tal & Quist (2025)

| Target | Holder and source | Place | Their words | Our wording | Status |
|--------|-------------------|-------|-------------|-------------|--------|
| OLD    | Marsh-Ito & Delgado (2020) | p. 112, Discussion | "we recommend Pearson-based parallel analysis for ordinal items, which is simpler and as accurate" | recommended parallel analysis on Pearson correlations for ordinal items | verified |
| HARM   | shown by us, leaf 1a | report/results/summary.csv | - | Pearson PA keeps too few factors with four skewed categories and 100 cases | verified (leaf 1a passed 2026-11-25) |

Hidden reason (never enters the text): a first-author methods paper for the qualifying portfolio.
Boundary, not claimed: other loading levels, more than two factors, three-point or seven-point items, common-factor eigenvalues, ordinal reference data.

## Leaving phase 1 (pyramid, frozen with the report)

Answer (top with its verdict): With four skewed categories, polychoric parallel analysis kept the right number of factors more often than Pearson parallel analysis at n = 100 (84.5% vs 69.5%); at n = 300 both were always right.
Citable rule (final wording): If items have four skewed categories and the sample is near 100, run parallel analysis on polychoric correlations.
Template profile: Fennimore-Tal & Quist (2025), counting unit = English words of body text, headings, captions, tables and references excluded. Section order: Abstract, Introduction (no heading), Method, Results, Discussion. Heading style: APA level 1 only. Paragraphs and words: Abstract 1 / 60 (unstructured); Introduction 1 / 110; Method 1 / 120; Results 1 / 110; Discussion 1 / 100. Figures and tables: 2 figures, 2 tables. Abstract form: one unstructured paragraph, ends with the rule. References: 6.

### Pyramid
| Section | Level | Label (printed) | Verdict (first sentence) | Object | Node |
|---------|-------|-----------------|--------------------------|--------|------|
| Introduction | para | - | Researchers who build short scales with four response options often check how many factors to keep with parallel analysis. | - | HARM |
| Method | 1 | Method | We simulated eight items from a two-factor model and ran both methods on the same data sets. | - | design |
| Method | 2 | Data-generating model | The model had loadings of .55 and a factor correlation of .30, the parent's levels. | Figure 1 | design |
| Method | 2 | Cells and methods | The three cells are listed in Table 1. | Table 1 | design |
| Results | 1 | Results | With 100 cases, Pearson parallel analysis kept too few factors in 30.5% of data sets, and polychoric parallel analysis did better; with 300 cases both were always right. | - | TOP |
| Results | 2 | Pearson parallel analysis with 100 cases | — | - | 1 |
| Results | 3 | Accuracy | With 100 cases, Pearson parallel analysis kept two factors in 69.5% of data sets. | Table 2 | 1a |
| Results | 3 | Direction of errors | Every error of Pearson parallel analysis kept too few factors, at 100 cases and at 300. | - | 1b |
| Results | 2 | Polychoric against Pearson | — | - | 2 |
| Results | 3 | With 100 cases | Polychoric parallel analysis kept two factors in 84.5%, a gain of 15.0 points. | Figure 2 | 2a |
| Results | 3 | With 300 cases | With 300 cases, both methods kept two factors in every data set. | - | 2b |
| Results | 2 | Polychoric estimation with 100 cases | Polychoric estimation warned in 1.5% of data sets with 100 cases. | - | 3 |
| Results | object | Table 2. Factors kept by method and cell | Pearson errors were all too few factors; polychoric estimation warned in 1.5% of data sets at n = 100. | Table 2 | 1a |
| Results | object | Figure 2. Correct retention by sample size and method | Polychoric parallel analysis was right 15.0 points more often at n = 100 and equally often at n = 300. | Figure 2 | 2a |
| Method | object | Table 1. Design and replication of the parent | Cell R reproduced the parent's accuracy within .05. | Table 1 | design |
| Method | object | Figure 1. Simulation design | Three cells, one data set to both methods. | Figure 1 | design |
| Discussion | 1 | Discussion | We found that the Pearson rule loses accuracy with four skewed categories and 100 cases. | - | rule |

### Terms
| Object | Name | Symbol |
|--------|------|--------|
| PA on Pearson correlations | Pearson parallel analysis | Pearson PA (figure only) |
| PA on polychoric correlations | polychoric parallel analysis | Polychoric PA (figure only) |
| share of data sets with exactly 2 factors kept | accuracy (correct retention) | - |
| design cells | cell R, cell A, cell B | R, A, B |

### Claims
| Claim | Source | Status | Check file |
|-------|--------|--------|------------|
| The parent recommends Pearson PA for ordinal items | Marsh-Ito & Delgado (2020), p. 112 | verified | plan.md targets, OLD row |
| The parent's cells had five symmetric categories and n >= 250 | Marsh-Ito & Delgado (2020), Table 1 | verified | plan.md section 2 |
| Cell R reproduces the parent within .05 | report v1.0 | verified | report/CHECKS.md |
| Pearson PA accuracy .695 at n = 100, all errors under | report v1.0 | verified | report/results/summary.csv |
| Polychoric PA +.150 (95% CI .097 to .203) at n = 100 | report v1.0 | verified | report/results/diff.csv |
| Both methods 1.00 at n = 300 | report v1.0 | verified | report/results/summary.csv |
| Polychoric warnings .015 at n = 100 | report v1.0 | verified | report/results/poly-problems.csv |

Core references: Marsh-Ito & Delgado (2020); Quillfeather (2017); Fennimore-Tal & Quist (2025).

## Lists
Dots: paper/dots.md
Next fork: three-point and seven-point items; ordinal (not normal) reference data; one real scale run with both methods (K3, advisory for a letter); where between n = 100 and 300 the two methods meet.
