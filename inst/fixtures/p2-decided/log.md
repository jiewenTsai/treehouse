# log: fsa7-drift
Fixture: fictional project for treehouse tests. No real data, papers or people.
YYYY-MM-DD | TYPE | part | what | why or evidence | who
2026-11-24 | DECISION | plan | project started; plan.md, log.md, tests.md v0, reviewer-notes.md, status.yaml copied from templates; report/ and paper/ created empty | phase 1 day 1 of 21 | mentor
2026-11-24 | CHANGE | plan.Author | Author line filled: psychometrics, mid career | asked once, no private profile file | author
2026-11-24 | CHANGE | plan.candidate trees | trees A 0.50, B 0.30, C 0.20 written | prior from intuition cards (comparison shape) | mentor
2026-11-24 | DECISION | plan.1 | parent: Okafor & Lindqvist (2018) | author: "they kept every anchor and nobody checked" | author
2026-11-24 | CHANGE | plan.1 | diff written; TASK, OLD, NEW, HARM filled; paper type method property, shape comparison | author's words for HARM: "the % proficient change we report is off" | author
2026-11-24 | CHANGE | plan.3 | v1 top written by author (no qualifier) | chosen from three options the mentor offered | author
2026-11-25 | CHANGE | plan.2 | parent read: design Table 1, result Table 3, OLD quoted p. 214, status verified | parent PDF supplied by author | mentor
2026-11-25 | CHANGE | plan.candidate trees | A 0.50 -> 0.60, B 0.30 -> 0.25, C 0.20 -> 0.15 | parent keeps all 20 anchors with no screening, so the OLD habit is real | mentor
2026-11-25 | CHANGE | plan.1 | template paper Brennholt & Asante (2024) named and checked; neighbour trees written | same shape, target journal | mentor
2026-11-25 | CHANGE | plan.3 | tree: 3 sub-claims, 8 leaves; kill leaf 2a; confidences 1 high, 2 low, 3 medium | confidences from author | author
2026-11-25 | CHANGE | plan.3 | 2a threshold: bias in Δ%prof > 1 pp in any cell kills; 2c same; 2b false-flag > 5% | 1 pp from the state's annual report; 5% a convention, named as such | author
2026-11-25 | CHANGE | plan.4-6 | ghost deck, rule, targets table (OLD verified, HARM shown by us, leaf 1a) filled | steps 4 to 6 | mentor
2026-11-25 | TEST | Gate 1 | tests.md v1; S22 fail: Δ%prof used in thresholds but missing from Quantities | plan.md section 3 | test
2026-11-25 | TEST | Gate 1 | K1, S0, S1, S2, S5, F1, T2/T3 OLD, T6 pass | plan.md sections 1 to 6 | test
2026-11-25 | NOTE | Gate 1 L3 | objections: drift size arbitrary; 0.3 logit flag rule is a convention; Rasch only | author acts on the first (drift size from the state manual); others to reviewer-notes.md | test
2026-11-25 | CHANGE | plan.3 | Quantities line: Δ%prof, bias, false-flag rate, c defined; design drift size set to |N(0.35, 0.2)| from the state manual | S22 fail; L3 first objection | mentor
2026-11-26 | TEST | Gate 1 | S22 pass on rerun | Quantities line now defines every threshold quantity | test
2026-11-26 | TEST | Gate 1 | Gate 1 CLEAR; tests.md v2 with rows of Gates 2 to 5 | 9 of 9 blocking pass | test
2026-11-26 | FREEZE | plan.3 | tree frozen | Gate 1 passed | mentor
2026-11-27 | CHANGE | report | report files named: tables/leaf2a_summary.csv (cell, bias_fixed, bias_purif, mcse, lo95, hi95, false_flag_rate), estimates/leaf2a_reps.csv | running the leaves, step 1 | mentor
2026-11-27 | CHANGE | report | R/sim_lib.R and R/leaf2a_kill.R written; R/make_fsa7_data.R made data/fsa7_anchor_estimates.csv (simulated) | one program feeds 2a, 2b, 2c, 2d | mentor
2026-11-29 | NOTE | leaf 2a | checks pass: 0% cell bias 0.018 (fixed) and 0.026 (purif) pp; 400 of 400 reps converged | tables/leaf2a_summary.csv | mentor
2026-11-29 | NOTE | leaf 2a | KILL LEAF read: purif bias 0.29 [0.21, 0.38] at 10%, 0.66 [0.55, 0.76] at 20% pass; 1.08 [0.95, 1.20] at 30% inconclusive (crosses 1 pp); passed in part | tables/leaf2a_summary.csv; figures/fig1_leaf2a.png | mentor
2026-11-29 | CHANGE | report | Figure 1 made: report/figdata/fig1_leaf2a.csv, report/figdata/fig1_leaf2a.R, figures/fig1_leaf2a.png and .pdf | object of leaf 2a | mentor
2026-11-30 | DECISION | decision point | NARROW: top gets "as long as drift affects at most a fifth of the anchors"; rule gets the same condition | 2a passed at 10 and 20%, inconclusive at 30%; ghost row 2a, inconclusive column | author
2026-11-30 | REREAD | leaf 2a | reading changed from "purification recovers Δ%prof at 10 to 30% drift" to "up to 20% drift; 30% inconclusive, reported in Limitations" | kill-leaf result 2026-11-29; qualifier added after the run, to be named as such in the report | author
2026-11-30 | CHANGE | plan | top and Answer v2, rule v2, plan version v2; candidate trees A merged into A' 0.70, B 0.25 -> 0.10 | decision point; fixed-set bias 1.3 to 3.9 pp in the same run | mentor
2026-12-01 | NOTE | leaf 2b | checks pass (800 of 800 reps); false-flag rate 0.27% [0.16, 0.38] (20 anchors), 2.4% [2.0, 2.9] (10 anchors); passed | tables/leaf2b_summary.csv | mentor
2026-12-02 | NOTE | leaf 2c | checks pass: 0% cell bias -0.014 pp; 400 of 400 reps converged; 20% cell purif bias 1.13 [0.92, 1.35]; inconclusive | tables/leaf2c_summary.csv | mentor
2026-12-02 | NOTE | leaf 2c | ghost row: rule names 20 anchors as tested; 10 anchors as untested territory | plan.md ghost deck 2c | mentor
2026-12-02 | DECISION | leaf 3b | dropped; moved to next-fork list | author: "school flips are a different paper" | author
2026-12-03 | STATUS | plan | phase 1 day 10 of 21; Gate 1 pass; NARROW; 2a 2b 2c read, 3b dropped; next: read 2d | status mode | mentor
2026-12-03 | NOTE | leaf 2d | run started: R/leaf2d_onepass.R | next leaf by order (sub-claim 2, low) | mentor
