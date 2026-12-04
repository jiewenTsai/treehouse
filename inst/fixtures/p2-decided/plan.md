# plan: fsa7-drift
Fixture: fictional project for treehouse tests. No real data, papers or people.
Author: Fixture Author, psychometrics, mid career      Target readers: state assessment psychometricians and technical advisory committees
Working title: Purify the anchors first: item drift and the reported change in percent proficient
Target journal: Fictional Measurement Review
Status: active
Answer: When some FSA-7 anchor items drift between years, purifying the anchor set before linking recovers the year-to-year change in percent proficient, while keeping every anchor overstates it, as long as drift affects at most a fifth of the anchors. (verdict pending, Gate 2)
Phase: 1 explore   since 2026-11-24   day 10 of 21
Decision point: NARROW on 2026-11-30
Plan version: v2 on 2026-11-30   mentor 8.1.0
Frozen: tree 2026-11-26 / report - / pyramid -

| Gate      | State   | Date |
|-----------|---------|------|
| 1 Framing | pass    | 2026-11-26 |
| Decision  | NARROW  | 2026-11-30 |
| 2 Report  | not run |      |
| 3 Pyramid | not run |      |
| 4 Draft   | not run |      |
| 5 Release | not run |      |

Blocking tests: 9 pass / 0 fail / 27 not run   tests.md v2

## Phase 1: explore

### Candidate trees (prior x evidence)
| Tree | Top (one line) | Kill leaf | P at T0 | Evidence that moved it | P now |
|------|----------------|-----------|---------|------------------------|-------|
| A    | Purification recovers the change in % proficient; the fixed set overstates it | 2a | 0.50 | parent read: 20 anchors kept, no screening (+0.10); kill leaf 2a partial, holds to 20% drift (merged with the qualifier, now A') | A' 0.70 |
| B    | The fixed-set error is too small to matter; the paper is a short note | 1a | 0.30 | kill-leaf run shows fixed-set bias 1.3 to 3.9 pp at 10 to 30% drift (-0.20) | 0.10 |
| C    | Purification helps only when drift runs one way | 1b | 0.20 | none yet (1b todo) | 0.20 |

### 1. Parent and diff
Parent: Okafor & Lindqvist (2018), Fictional Measurement Review
Template paper: Brennholt & Asante (2024), Fictional Measurement Review: comparison of linking methods under item drift (checked 2026-11-25)
Core papers (five at most): Brennholt & Asante (2024), template; Varga & Mensah (2023), dependency (displacement statistic); Fictional State Department of Education (2019) FSA technical manual, dependency (0.3 logit flag rule, observed drift sizes); Tamura (2021), issue (purification can remove clean items when drift is widespread)
Neighbour trees (template + up to 4, same shape, target journal):
- Brennholt & Asante (2024): top "robust linking beats mean-mean under drift" / kill leaf: 25% drift cell / object: bias figure by drift share
- Varga & Mensah (2023): top "displacement flags drift with few false flags at n >= 1000" / kill leaf: n = 500 cell / object: flag-rate table
Paper type: method property (shape: comparison)

Diff: Okafor & Lindqvist did year-to-year linking of FSA-7 with a fixed anchor set of all 20 common items. We do year-to-year linking with iterative anchor purification before linking, because the fixed set, when some anchors drift, overstates the change in percent proficient that the state reports.
- TASK: link two years of FSA-7 through common anchor items and report the change in percent proficient
- OLD: mean-mean Rasch linking on all 20 common items, no drift screening
- NEW: iterative purification (flag anchors with |displacement| > 0.3 logits, relink, repeat until the set is stable), then mean-mean linking
- HARM: an overstated (or understated) year-to-year change in percent proficient, in percentage points, which the state reports and acts on when it reaches 1 pp

### 2. What the parent covers (read the parent first)
Parent's design table: Table 1 (FSA-7 forms, 20 anchors, n about 2000 per year)       Result table to redo: Table 3 (linking constant 0.142 logits, change in % proficient +5.1 pp)
What NEW adds to it: drift screening and purification; drift share varied 0 to 30%; a short anchor set (10 items); a known truth by simulation
OLD in the parent's words: "All 20 common items were retained as anchors; no screening for parameter drift was performed." (p. 214, Linking section)   status: verified
HARM: shown by us, leaf 1a

### 3. Hypothesis tree
TOP (question -> Day One Answer): Does keeping every anchor distort the reported change in % proficient, and does purification fix it? -> When some FSA-7 anchor items drift between years, purifying the anchor set before linking recovers the year-to-year change in percent proficient, while keeping every anchor overstates it, as long as drift affects at most a fifth of the anchors.
(v1 top, 2026-11-24 to 2026-11-30, without "as long as drift affects at most a fifth of the anchors"; qualifier added at the decision point, see log 2026-11-30)
Logic check: if the fixed set does not overstate (1), or purification does not recover the change (2), or the two give the same reported change on FSA-7 data (3), the top falls.

1 Keeping every anchor overstates the change in % proficient when some anchors drift.   confidence: high
  1a test: fixed anchor set vs truth, 20 anchors, drift share 0/10/20/30%
     kill if: bias in Δ%prof < 1 pp in every drifting cell (95% interval below 1)   source: 1 pp is the smallest change the state's annual report flags
     checks: bias within ±0.2 pp at 0% drift; all replications complete
     object: Table 2
  1b test: fixed anchor set vs truth with mixed-direction drift (half easier, half harder), 20% drift
     kill if: direction: fixed-set bias in Δ%prof at or below 0 (95% interval at or below 0; inconclusive if it contains 0)   source: direction only, sign of the bias
     checks: as 1a
     object: Table 3
2 Purification recovers the change in % proficient.   confidence: low
  2a test: purification vs truth, 20 anchors, n = 2000 per year, one-way drift, drift share 10/20/30%
     kill if: bias in Δ%prof > 1 pp in any cell (pass: 95% interval below 1; fail: above 1; inconclusive: crosses 1)   source: 1 pp, smallest change the state's annual report flags
     checks: bias within ±0.2 pp at 0% drift for both methods; purification converges in 10 iterations; all replications complete
     object: Figure 1                                KILL LEAF
  2b test: share of clean anchors removed when no anchor drifts (20 anchors n = 2000; 10 anchors n = 1000)
     kill if: false-flag rate > 5% in either cell   source: convention, named as such
     checks: all replications complete
     object: Table 4
  2c test: purification vs truth with a short anchor set, 10 anchors, n = 1000 per year, 20% drift
     kill if: bias in Δ%prof > 1 pp (same reading as 2a)   source: as 2a
     checks: bias within ±0.2 pp at 0% drift; all replications complete
     object: Table 5
  2d test: iterative purification vs one-pass screening, 20 anchors, n = 2000, drift 10/20%
     kill if: direction: purification bias larger than one-pass in any cell (95% interval of the difference above 0)   source: author's hedge, direction only (card 21)
     checks: as 2a
     object: Table 6
3 On FSA-7 data, purification changes the reported change in % proficient by an amount the state would act on.   confidence: medium
  3a test: OLD and NEW on the FSA-7 year-1/year-2 anchor estimates; difference in reported Δ%prof
     kill if: difference in reported Δ%prof below 1 pp (95% interval below 1; inconclusive if it contains 1)   source: 1 pp, as 1a (the state's own flag)
     checks: parent's Table 3 linking constant replicated within 0.01 logits
     object: Table 7
  3b test: school-level proficiency classification flips, OLD vs NEW   DROPPED 2026-12-02 (author: out of scope; next fork)
     object: -

Quantities (name, definition, units):
- Δ%prof: % proficient in year 2 minus year 1, both on the year-1 scale, cut 0.6 logits; percentage points (pp)
- bias: mean over replications of estimated Δ%prof minus true Δ%prof; pp; with Monte Carlo SE (MCSE) and 95% interval
- false-flag rate: removed non-drifting anchors / all non-drifting anchors, pooled over replications; proportion
- c: mean-mean linking constant; logits
Negligible range (when the top claims absence or agreement): |bias| < 1 pp
Precision: 400 replications give MCSE 0.04 to 0.11 pp (95% half-width at most 0.21 pp), against a range of width 2 pp
Order: 2a (kill), then sub-claim 2 (low): 2b, 2c, 2d; then sub-claim 3 (medium): 3a; then sub-claim 1 (high): 1a, 1b

Design: factors: drift share 0/10/20/30% (parent: none), drift size |N(0.35, 0.2)| logits easier in year 2 (state technical manual), anchors 20 (parent) and 10, n 2000 (parent) and 1000 per year / methods: fixed anchor set (OLD, plain baseline), one-pass screening (what states fall back to), iterative purification (NEW), all mean-mean Rasch linking with the 0.3 logit flag rule from the manual / outcomes: bias in Δ%prof, false-flag rate / replications: 400 per cell / failed runs: purification not converged in 10 iterations, counted per cell

### 4. Ghost deck
| Leaf | Caption, numbers blank | Kill if | If it fails, the paper becomes | If inconclusive, the paper claims |
|------|------------------------|----------------|--------------------------------|-----------------------------------|
| 1a | Table 2. The fixed set overstates Δ%prof by __ to __ pp at 10 to 30% drift | < 1 pp in every drifting cell kills | a note: purification is a cheap check with no harm shown (tree B) | the harm only above __% drift |
| 1b | Table 3. With mixed drift, the fixed-set bias is __ pp | direction only | the top drops "overstates" for "distorts" | the harm only for one-way drift (tree C) |
| 2a | Figure 1. Purification keeps Δ%prof bias at __, __, __ pp at 10, 20, 30% drift; the fixed set at __, __, __ | > 1 pp in any cell | a technical note on how far the fixed set errs; no rule | **narrowed paper**: purification recovers Δ%prof up to the largest drift share whose interval stays below 1 pp; larger shares go to Limitations |
| 2b | Table 4. Purification removes __% of clean anchors when none drift | > 5% | the rule gains a minimum anchor count | false flags reported as a cost, no claim |
| 2c | Table 5. With 10 anchors, purification bias is __ pp at 20% drift | > 1 pp | the rule needs at least 20 anchors | the rule names 20 anchors as tested; 10 anchors as untested territory |
| 2d | Table 6. Iteration cuts bias from __ (one pass) to __ pp | direction only | iteration adds nothing; the rule says screen once | the rule names screening, not iteration |
| 3a | Table 7. On FSA-7, OLD reports __ pp and NEW __ pp change | difference < 1 pp kills | the real-data harm is below the state's flag; the top keeps the simulation claim only | the real-data difference is reported as unclear |

### 5. The rule
Rule: if a state links two years of a test through a common anchor set and expects drift in at most a fifth of the anchors, its psychometricians should purify the anchors iteratively before linking instead of keeping every anchor.
Supporting purposes (0-2): purification costs little when nothing drifts (2b)

### 6. Fit and targets
Fit: target journal published this type: Brennholt & Asante, 2024

| Target | Holder and source | Place | Their words | Our wording | Status |
|--------|-------------------|-------|-------------|-------------|--------|
| OLD    | Okafor & Lindqvist (2018) | p. 214, Linking | "All 20 common items were retained as anchors; no screening for parameter drift was performed." | The parent linked on all 20 common items without drift screening. | verified 2026-11-25 |
| HARM   | shown by us, leaf 1a | - | - | Keeping every anchor overstates the change in % proficient when some anchors drift. | unverified (leaf 1a todo) |

Hidden reason (never enters the text): the author sits on the fictional state's technical advisory committee and wants a citable reason to change its linking procedure.
Boundary, not claimed: Rasch model only; one test, one grade, two years; drift that makes items easier; no claim about 3PL or about drift above 30%.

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

### Claims
| Claim | Source | Status | Check file |
|-------|--------|--------|------------|

## Lists
Dots:
Next fork:
- School-level classification flips under drift (leaf 3b, dropped 2026-12-02)
- What to do when more than a fifth of the anchors drift (2a, 30% cell)
- Drift screening under the 3PL model (reviewer note, L3)
