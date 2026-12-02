# log: RMS-4 short form
Fixture: fictional project for treehouse tests. No real data, papers or people.
YYYY-MM-DD | TYPE | part | what | why or evidence | who
2026-11-28 | CHANGE | project | plan.md, log.md, tests.md v0, reviewer-notes.md, status.yaml from templates; report/ and paper/ empty | new project; phase 1 day 1 | mentor
2026-11-28 | CHANGE | plan.Author | Fixture Author, educational measurement, early career | no private profile; asked once | author
2026-11-28 | NOTE | plan.candidates | trees A .45, B .35, C .20 at T0 | intuition cards 1, 20 as prior | mentor
2026-11-28 | DECISION | plan.parent | parent = Hollis & Tran (2019) | author brought the PDF; it states OLD | author
2026-11-28 | CHANGE | plan.diff | diff sentence, TASK, OLD, NEW, HARM written | author: "teachers pick the reading group from the short form" | author
2026-11-28 | DECISION | plan.type | description, shape instrument | the claim is about one form, not a method | author
2026-11-28 | CHANGE | plan.2 | parent Table 1 and Table 4; OLD quote p. 14, verified | read at the passage | mentor
2026-11-28 | NOTE | plan.candidates | A .45->.60, B .35->.30, C .20->.10 | parent has only part-whole r; author: "the reliability number is not what bothers me" | mentor
2026-11-28 | CHANGE | plan.1 | template Marrow & Quill (2025), checked; neighbour trees (2) | same shape in target journal | mentor
2026-11-28 | CHANGE | plan.tree | tree v1: 3 sub-claims, 5 leaves; kill leaf 3a | instrument shape: agreement on the subsample measured both ways (card 20) | mentor
2026-11-28 | CHANGE | plan.ghost | ghost deck, 5 rows | step 4 | mentor
2026-11-28 | CHANGE | plan.rule | rule written | step 5 | author
2026-11-28 | CHANGE | plan.targets | OLD verified; HARM shown by us, leaf 3b | step 6 | mentor
2026-11-29 | CHANGE | plan.tree | top in author's words replaces [ASSUMED]; confidences 1 high, 2 medium, 3 low | asked before hand-over | author
2026-11-29 | CHANGE | plan.tree.3a | kill if lower bound of rho < .85 | precision target from fall data, logged before the run | author
2026-11-29 | CHANGE | plan.tree.3b | kill if upper bound > 8% at 25% cut | teachers re-check about 2 of 25 children anyway | author
2026-11-29 | CHANGE | plan.tree.2a | direction-only leaf, no size threshold | author hedge "not sure by how much" (card 21) | mentor
2026-11-29 | NOTE | tests.md | v1: objects filled for Gate 1 | first Gate 1 run, fresh chat | test
2026-11-29 | TEST | gate1.K1 | pass | plan.md tree 3a KILL LEAF, ghost row 3a | test
2026-11-29 | TEST | gate1.S0 | pass | plan.md TOP, author's sentence | test
2026-11-29 | TEST | gate1.S1 | pass | plan.md Parent; core papers with roles | test
2026-11-29 | TEST | gate1.S2 | pass | plan.md Diff, all slots filled | test
2026-11-29 | TEST | gate1.S5 | pass | plan.md 2: Table 1, Table 4, what NEW adds | test
2026-11-29 | TEST | gate1.S22 | fail | top claims agreement, no negligible range; planned n = 60 gives an interval wider than any range | test
2026-11-29 | TEST | gate1.F1 | pass | Marrow & Quill (2025) in target journal | test
2026-11-29 | TEST | gate1.T2-T3 | pass | OLD row read at p. 14; wording matches scope and strength | test
2026-11-29 | TEST | gate1.T6 | pass | HARM shown by us, leaf 3b named | test
2026-11-29 | NOTE | gate1.L3 | objections: part-whole inflation; ordinal omega assumes normal latent responses; subsample not random | author acts on the first; the other two to reviewer-notes.md | test
2026-11-29 | CHANGE | plan.tree.3a | correlate with the 18 non-overlapping items, standalone short form | L3 objection 1 (part-whole) | author
2026-11-30 | CHANGE | plan.tree | negligible range 0-8% flag disagreement at 25% cut; subsample n = 60 -> 150 | S22 fail; n = 150 gives about +/- 3 points against 8 | author
2026-11-30 | CHANGE | plan.version | plan v2 | S22 fix | mentor
2026-11-30 | TEST | gate1.S22 | pass | negligible range named; precision line +/- 3 against 8 | test
2026-11-30 | NOTE | gate1 | CLEAR; 9 rows pass | rerun of S22 only; other rows unchanged since 11-29 | test
2026-11-30 | FREEZE | plan.tree | tree, ghost deck, rule, targets frozen with Gate 1 | gate passed | mentor
2026-11-30 | NOTE | tests.md | v2: rows of Gates 2-5 added (description paper: P2, P4) | Gate 1 passed | test
2026-12-01 | NOTE | session | phase 1 day 4 / 21 | countdown | mentor
2026-12-01 | CHANGE | report | VERSION v0.1; make-data-fall.R -> data-fall.csv (n = 412) | fixture stand-in for the fall administration | mentor
2026-12-01 | NOTE | leaf.3a | RUNNING: December forms given to 6 classes (n = 150); keying in progress | kill leaf started first | mentor
2026-12-01 | DECISION | order | run 2a on fall data while 3a and 3b wait for keying; 3a stays first to be read | 3b needs the same December data; 2a is the lowest-confidence leaf runnable now | author
2026-12-01 | NOTE | next-fork | invariance across grades 3-5 to the next-fork list | does not move the paper toward the decision point | mentor
2026-12-02 | NOTE | session | phase 1 day 5 / 21 | countdown | mentor
2026-12-02 | NOTE | leaf.2a | checks pass: alpha .818 (parent .82); min eigenvalue .395; WLSMV converged | report/CHECKS.md | mentor
2026-12-02 | NOTE | leaf.2a | passed: omega_ord .869, alpha .818, difference .052 [.046, .061], interval above 0 | report/leaf-2a-omega-alpha.csv | mentor
2026-12-02 | CHANGE | plan.claims | claim "omega_ord exceeds alpha on fall data" verified | report/leaf-2a-omega-alpha.csv | mentor
2026-12-03 | NOTE | session | phase 1 day 6 / 21; decision point due by day 7 | countdown | mentor
2026-12-03 | NOTE | leaf.3a | still RUNNING: 112 of 150 forms keyed | keying | author
2026-12-03 | STATUS | project | phase 1 day 6; Gate 1 pass; 3a running; 2a passed; next: finish keying and read 3a | status mode | mentor
