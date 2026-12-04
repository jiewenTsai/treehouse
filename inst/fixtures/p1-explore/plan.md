# plan: RMS-4 short form
Fixture: fictional project for treehouse tests. No real data, papers or people.
Author: Fixture Author, educational measurement, early career      Target readers: grade-4 teachers and school psychologists who screen reading motivation; scale developers
Working title: Does the six-item RMS-4 pick the same children? Ordinal omega and rank agreement with the 24-item form
Target journal: Journal of Fictional School Measurement
Status: active
Answer: The 6-item RMS-4 short form flags the same least-motivated quarter of a grade-4 class as the 24-item form, and its reliability should be reported as ordinal omega rather than alpha.
Phase: 1 explore   since 2026-11-28   day 6 of 21
Decision point: [GO / NARROW / PIVOT / STOP] on [date]
Plan version: v2 on 2026-11-30   mentor 8.1.0
Frozen: tree 2026-11-30 / report - / pyramid -

| Gate      | State   | Date |
|-----------|---------|------|
| 1 Framing | pass    | 2026-11-30 |
| Decision  | not run |      |
| 2 Report  | not run |      |
| 3 Pyramid | not run |      |
| 4 Draft   | not run |      |
| 5 Release | not run |      |

Blocking tests: 9 pass / 0 fail / 28 not run   tests.md v2

## Phase 1: explore

### Candidate trees (prior x evidence)
| Tree | Top (one line) | Kill leaf | P at T0 | Evidence that moved it | P now |
|------|----------------|-----------|---------|------------------------|-------|
| A    | Short form flags the same children as the long form; report omega, not alpha | rank and flag agreement on a both-forms subsample | .45 | parent reports only part-whole r (+); author's complaint is flagging (+) | .65 |
| B    | Short form is fine for class averages but loses the low end, so it should not be used to flag | test information at the bottom-quarter cut | .35 | parent's items skew high, few low categories (+); author never named averages (-) | .25 |
| C    | Alpha vs omega is the whole paper: alpha understates short-form reliability | omega minus alpha on fall data | .20 | author: "the reliability number is not what bothers me" (-) | .10 |

### 1. Parent and diff
Parent: Hollis & Tran (2019), Journal of Fictional Assessment
Template paper: Marrow & Quill (2025), short form of a fictional maths-anxiety scale, Journal of Fictional School Measurement (checked 2026-11-28)
Core papers (five at most): Penrose-Vale (2016), ordinal omega for Likert items: dependency / Ostrander (2021), rank agreement for screening forms: dependency / Marrow & Quill (2025): template
Neighbour trees (template + up to 4, same shape, target journal):
- Marrow & Quill (2025): top "8-item form ranks students as the 30-item form" / kill leaf: standalone-form rank agreement / object: agreement table
- Fenwick & Ashdown (2024): top "short form holds across grades 3-5" / kill leaf: invariance at grade 3 / object: fit-by-grade table
Paper type: description (shape: instrument)

Diff: Hollis & Tran (2019) did a check that the 6-item RMS-4 short form is fit for classroom screening with coefficient alpha on the six items. We do the check with ordinal omega plus rank and flag agreement with the 24-item form on a subsample measured both ways, because alpha cannot show whether teachers flag the same children, and schools use the short form to choose who joins a reading-motivation group.
- TASK: checking that the 6-item RMS-4 short form is fit for classroom screening
- OLD: coefficient alpha of the six items (plus a part-whole correlation with the 24-item form)
- NEW: ordinal omega, and rank and bottom-quarter flag agreement with the 24-item form on a standalone administration
- HARM: children flagged for, or left out of, the reading-motivation group because the short form ranks them differently (percent of a class flagged differently)

### 2. What the parent covers (read the parent first)
Parent's design table: Table 1 (n = 655, grades 3-5, three schools)       Result table to redo: Table 4 (alpha, 6-item and 24-item forms, grade 4)
What NEW adds to it: ordinal omega; short form given standalone (the parent scored it from the embedded items only); rank and flag agreement with the long form
OLD in the parent's words: "With an alpha of .82, the six-item form is reliable enough for classroom screening." (p. 14, Reliability)   status: verified
HARM: shown by us, leaf 3b

### 3. Hypothesis tree
TOP (question -> Day One Answer): Can the 6-item RMS-4 replace the 24-item form for screening? -> The 6-item RMS-4 short form flags the same least-motivated quarter of a grade-4 class as the 24-item form, and its reliability should be reported as ordinal omega rather than alpha.
Logic check: 1, 2 and 3 true => top true; 3 false => the short form cannot replace the long form for flagging; 2 false => "rather than alpha" falls; 1 false => one total score is not defensible.

1 The six items measure one factor and keep their information where flagging happens.   confidence: high
  1a test: one-factor ordinal CFA (WLSMV) of the six items, fall data
     kill if: CFI below .95 or any standardized loading below .40   source: convention named as such
     checks: converged; no negative residual variance; thresholds ordered
     object: Table 2 (loadings and fit)
  1b test: test information of short and long form at the bottom-quarter cut (theta = -0.67), graded response model, fall data
     kill if: none (describe only)                 source: -
     checks: GRM converged; item 18-rest correlations above .30
     object: Figure 2 (information curves, both forms)
2 Alpha understates the short form's reliability; ordinal omega is the better report.   confidence: medium ("I think omega is higher, not sure by how much")
  2a test: omega_ord minus alpha, 2000 bootstrap draws, fall data
     kill if: direction: 95% interval of omega_ord minus alpha lies below 0; inconclusive if it contains 0      source: direction only (author's hedge, card 21)
     checks: alpha replicates the parent's .82 within .02; polychoric matrix positive definite; one-factor model converges
     object: Table 3 (alpha, omega_ord, difference, intervals)
3 The short form ranks children as the long form does, closely enough that teachers flag the same children.   confidence: low
  3a test: Spearman rho, standalone short-form total vs the 18 non-overlapping long-form items, December subsample
     kill if: lower 95% bound of rho below .85        source: precision target from fall data: rho .85 moves about 2 of 25 children across the bottom-quarter cut
     checks: both forms the same week; at most 5% of either form missing; short form given first
     object: Figure 3 (scatter of ranks, cut lines)              KILL LEAF
  3b test: percent of children flagged differently (bottom 10%, 25%, 33% on each form), December subsample
     kill if: upper 95% bound above 8% at the 25% cut   source: smallest change a reader would act on (teachers re-check about 2 of 25 children anyway)
     checks: as 3a
     object: Table 4 (flag agreement by cut)

Quantities (name, definition, units): alpha = coefficient alpha on raw 1-4 scores; omega_ord = (sum lambda)^2 / ((sum lambda)^2 + sum(1 - lambda^2)) from one-factor loadings on polychoric correlations; rho = Spearman rank correlation of totals; flag disagreement = percent of children in the bottom k% on one form and not the other, of all children
Negligible range (when the top claims absence or agreement): flag disagreement 0 to 8% of a class at the 25% cut
Precision: n = 150 gives a 95% interval of about +/- 3 points at 4% disagreement, against a range of 8 points
Order: 3a (kill leaf), then 3b, 2a, 1b, 1a

Design: fall administration, 24-item form, n = 412 grade-4 children, schools A and B (parent's Table 1 design, grade 4 only) / December subsample n = 150 (six classes), standalone short form then 24-item form, same week / methods: alpha (parent's baseline), omega_ord (WLSMV), part-whole r (parent's check, reported beside), rho and flag agreement / outcomes as in Quantities / bootstrap 2000 draws / missing forms counted, not dropped

### 4. Ghost deck
| Leaf | Caption, numbers blank | Kill if | If it fails, the paper becomes | If inconclusive, the paper claims |
|------|------------------------|----------------|--------------------------------|-----------------------------------|
| 1a | Table 2. One-factor ordinal CFA: loadings __ to __, CFI __, RMSEA __ | CFI < .95 or a loading < .40 | a two-factor short form; scoring note | one total score with a caution |
| 1b | Figure 2. Information at theta -0.67: short __, long __ | none | a narrower top: averages, not flagging | - (described) |
| 2a | Table 3. alpha __ [__, __], omega_ord __ [__, __], difference __ | interval below 0 | top drops "rather than alpha"; agreement paper only | omega and alpha both reported, no preference |
| 3a | Figure 3. rho __ [__, __] between standalone short form and 18-item score | lower bound < .85 | technical note: short form for class averages only (tree B) | rank agreement uncertain; claim only 3b's cut |
| 3b | Table 4. Flagged differently: __% (10%), __% (25%), __% (33%) | upper bound > 8% at 25% | narrower rule: flag at a cut where agreement holds, or none | short form as a first pass, long form to confirm |

### 5. The rule
Rule: if a grade-4 teacher screens a class for the least-motivated quarter, the teacher should give the 6-item RMS-4 and report ordinal omega instead of giving the 24-item form or citing alpha.
Supporting purposes (0-2): report omega_ord for short Likert forms (leaf 2a)

### 6. Fit and targets
Fit: target journal published this type: Marrow & Quill (2025)

| Target | Holder and source | Place | Their words | Our wording | Status |
|--------|-------------------|-------|-------------|-------------|--------|
| OLD    | Hollis & Tran (2019) | p. 14, Reliability | "With an alpha of .82, the six-item form is reliable enough for classroom screening." | The parent judged the short form fit for screening from alpha (.82). | verified |
| HARM   | shown by us | leaf 3b | - | Children flagged differently by the two forms, percent of class | shown by us, leaf 3b |

Hidden reason (never enters the text): (kept by the author)
Boundary, not claimed: grades other than 4; change over time; invariance across schools

## Leaving phase 1 (pyramid, frozen with the report)

Answer (top with its verdict):
Citable rule (final wording):
Template profile: [section order, heading style, paragraphs and words per section, figures and tables, abstract form, references]

### Pyramid
| Section | Level | Label (printed) | Verdict (first sentence) | Object | Leaf or purpose |
|---------|-------|-----------------|--------------------------|--------|-----------------|

### Terms
| Object | Name | Symbol |
|--------|------|--------|
| reliability, ordinal | ordinal omega | omega_ord |
| flag | bottom-quarter flag | - |

### Claims
| Claim | Source | Status | Check file |
|-------|--------|--------|------------|
| Parent reports alpha .82 for the 6-item form | Hollis & Tran (2019), p. 14 | verified | plan.md targets table |
| omega_ord exceeds alpha on fall data | report/leaf-2a-omega-alpha.csv | verified | report/CHECKS.md |

## Lists
Dots:
Next fork:
- Invariance of the short form across grades 3-5 (raised 2026-12-01)
