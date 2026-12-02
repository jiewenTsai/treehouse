# log: pa-ordinal
Fixture: fictional project for treehouse tests. No real data, papers or people.
YYYY-MM-DD | TYPE | part | what | why or evidence | who
2026-11-10 | NOTE | project | plan.md, log.md, tests.md v0, reviewer-notes.md, status.yaml copied from templates; report/ and paper/ created empty | mentor 8.1.0 Files section | mentor
2026-11-10 | CHANGE | plan.author | Author line: Fixture Author, quantitative methods, doctoral student | asked once, no profile file | author
2026-11-10 | NOTE | plan.candidates | trees A .50, B .30, C .20 | prior from intuition cards | mentor
2026-11-10 | DECISION | plan.parent | parent = Marsh-Ito & Delgado (2020) | author picked it from two candidate parents | author
2026-11-10 | CHANGE | plan.diff | diff in rule form: Pearson PA recommended; under 4 skewed categories and n 100-300 it keeps too few factors; polychoric PA avoids it | author's complaint: "small samples merge my factors" | author
2026-11-10 | DECISION | plan.type | method property, comparison; target Fictional Methods Letters; template Fennimore-Tal & Quist (2025) | two letters of this shape there in 2024-2025 | author
2026-11-11 | CHANGE | plan.parent-covers | design Table 1, result Table 2 (n 500, .55, 2 factors); OLD quote p. 112 verified | parent PDF read | mentor
2026-11-11 | NOTE | plan.candidates | A .50->.65, B .30->.25, C .20->.10 | parent's cells stop at n 250 with 5 symmetric categories; author: small n is what bothers them | mentor
2026-11-11 | CHANGE | plan.tree | top, 3 sub-claims, 5 leaves, kill leaf 2a | mentor offered A and B trees; author picked A and wrote the top | author
2026-11-11 | DECISION | plan.tree.2a | kill if 95% interval of polychoric - Pearson accuracy at cell A <= 0; inconclusive if it contains 0; 200 reps (MC SE ~.03 vs distance ~.10) | direction-only, card 21 | author
2026-11-11 | DECISION | plan.tree.1a | kill if Pearson accuracy >= .90 at cell A | convention named as such | author
2026-11-11 | DECISION | plan.tree.3a | kill if polychoric warning share > .10 at cell A | convention named as such | author
2026-11-11 | CHANGE | plan.ghost-deck | five rows | from the tree | mentor
2026-11-11 | CHANGE | plan.rule | if four skewed categories and n near 100, use polychoric PA | author's wording | author
2026-11-11 | CHANGE | plan.targets | OLD verified p. 112; HARM shown by us, leaf 1a | parent read | mentor
2026-11-11 | NOTE | plan.handover | hand-over to Gate 1; unchecked rows none; assumed values none | step 6 | mentor
2026-11-12 | TEST | tests.md | v1 made (objects filled) | Gate 1 first run | test
2026-11-12 | TEST | K1 | pass | plan.md leaf 2a and ghost row | test
2026-11-12 | TEST | S0 | pass | plan.md TOP, author's sentence | test
2026-11-12 | TEST | S1 | pass | one parent, one dependency, one template | test
2026-11-12 | TEST | S2 | pass | rule form, all slots filled, HARM = too few factors | test
2026-11-12 | TEST | S5 | pass | parent Tables 1 and 2 named; NEW adds 4 skewed categories, n 100 and 300 | test
2026-11-12 | TEST | S22 | pass | 3 sub-claims with confidences, n varied by 2a/2b, quantities defined, design filled | test
2026-11-12 | TEST | F1 | pass | template paper in target journal | test
2026-11-12 | TEST | T2, T3 | pass | OLD row read at p. 112, wording matches | test
2026-11-12 | TEST | T6 | pass | HARM shown by leaf 1a | test
2026-11-12 | NOTE | L3 | three objections: normal reference data, one loading level, PCA eigenvalues; author keeps the design; two to reviewer-notes.md, normal reference data to boundary | advisory | test
2026-11-12 | TEST | tests.md | v2: rows of Gates 2-5 added | Gate 1 passed | test
2026-11-12 | FREEZE | plan.tree | tree frozen | Gate 1 passed | mentor
2026-11-15 | NOTE | report.2a | ran sim.R kill (cells R, A); checks pass: R 1.00/1.00 vs parent .97/.98, 500/500 counts; 2a diff .150 (95% CI .097 to .203) > 0: passed | report/results/raw-kill.csv, diff.csv | mentor
2026-11-15 | DECISION | plan.decision | GO | kill leaf 2a passed | author
2026-11-20 | NOTE | report.2b | ran sim.R rest (cell B); diff .000, both 1.00: described | report/results/raw-rest.csv, diff.csv | mentor
2026-11-20 | NOTE | plan.top | the top's "100 to 300" holds only at 100; to be reread at Gate 2 | leaf 2b | mentor
2026-11-22 | NOTE | report.3a | polychoric warning share .015 at cell A <= .10: passed | report/results/poly-problems.csv | mentor
2026-11-25 | NOTE | report.1a | Pearson accuracy .695 (95% CI .631 to .759) < .90: passed (HARM shown) | report/results/summary.csv | mentor
2026-11-27 | NOTE | report.1b | Pearson errors at cell A: under .305, over .000: described | report/results/summary.csv | mentor
2026-11-28 | CHANGE | report | summarise.R, derived.md, CHECKS.md, figdata/fig2-accuracy.csv and .R, figures/fig2-accuracy.png/.pdf, figures/fig1-design.mmd, reproduce.R | leaving phase 1 | mentor
2026-11-28 | CHANGE | plan.claims, plan.terms | claims (7 rows) and terms tables filled | leaving phase 1 | mentor
2026-11-30 | CHANGE | plan.template-profile | Fennimore-Tal & Quist (2025), words of body text; 60/110/120/110/100; 2 figures, 2 tables; 6 references | measured | mentor
2026-11-30 | DECISION | plan.phase | phase 1 past day 21; extended to day 22 (2026-12-01) | Gates 2 and 3 need one more day; nothing cut | author
2026-12-01 | REREAD | plan.top | top narrowed: polychoric PA better at n = 100; at n = 300 the two agree | leaf 2b: no difference at n = 300 | author
2026-12-01 | TEST | K2 | pass | kill leaf ran first (2026-11-15); both runs in report/VERSION; REREAD named in derived.md and plan Answer | test
2026-12-01 | TEST | K3 | not applicable | research letter; K3 advisory for a short note | test
2026-12-01 | NOTE | K3 | author: no real dataset; one real scale goes to next fork | advisory | test
2026-12-01 | TEST | C1 | pass | 7 claims rows, each with source and status | test
2026-12-01 | TEST | C2 | pass | check files exist | test
2026-12-01 | TEST | M1 | not applicable | compares existing methods | test
2026-12-01 | TEST | M2 | pass | polychoric warnings counted (3/200) | test
2026-12-01 | TEST | M3 | pass | truth known; accuracy, under, over; no failed runs dropped | test
2026-12-01 | TEST | M5 | pass | cell R within .05 of parent Table 2 | test
2026-12-01 | TEST | M6 | pass | one table, same data sets | test
2026-12-01 | TEST | M7 | pass | cell B: polychoric no better | test
2026-12-01 | NOTE | purpose interrogation | rule: met under conditions (n near 100; not at 300); results/diff.csv; author: "expected it to hold to 300; a reader can act on n near 100 today" | advisory | test
2026-12-01 | TEST | S19 | pass | template profile with counting unit | test
2026-12-01 | CHANGE | plan.pyramid | pyramid drafted from the tree | leaving phase 1 | mentor
2026-12-01 | DECISION | plan.pyramid | pyramid approved | author read it | author
2026-12-01 | TEST | D20 | pass | every leaf has a report file and one object; Figure 2 data and script in report/figdata; Figure 1 Mermaid source | test
2026-12-01 | TEST | D21 | pass | labels and verdicts match report v1.0; 2b verdict differs from top, REREAD logged | test
2026-12-01 | NOTE | outsider read | outsider: "who has n = 100?"; author: "pilot studies; keep" | advisory | test
2026-12-01 | FREEZE | report | report v1.0 | Gate 2 passed | mentor
2026-12-01 | FREEZE | pyramid | pyramid | Gate 3 passed | mentor
2026-12-02 | NOTE | phase | phase 2 (form) started | Gates 2 and 3 passed | mentor
2026-12-02 | CHANGE | paper.dots | paper/dots.md | from the frozen pyramid | mentor
2026-12-02 | CHANGE | paper | paragraphs: results, method, discussion, introduction, abstract | phase 2 step 2 | mentor
2026-12-02 | CHANGE | paper.files | setup, theory, report, sowhat, figures-tables, main.qmd, references.bib | mentor-apaquarto layout; not rendered here | mentor
2026-12-03 | DECISION | plan.phase | phase 2 past its one-day timebox (day 2); extended to 2026-12-03 | cold read and Gate 4 still to run; nothing cut | author
2026-12-03 | NOTE | paper.coldread | paper/coldread-report.md: no 阻擋, 1 重要 (eigenvalue type), 3 小 | mentor-coldread | coldread
2026-12-03 | TEST | D1 | pass | numbers match report v1.0 | test
2026-12-03 | TEST | D2 | pass | abstract, table, text agree | test
2026-12-03 | TEST | D3 | pass | names match terms table | test
2026-12-03 | TEST | D11 | pass | all sections within 20% of template (words) | test
2026-12-03 | TEST | D14 | pass | claims cite objects in the same sentence | test
2026-12-03 | TEST | D18 | fail | paper/report.qmd "As noted in the Method section" | test
2026-12-03 | TEST | D22 | pass | zones kept | test
2026-12-03 | TEST | C3 | pass | only verified claims | test
2026-12-03 | TEST | C5 | not applicable | fixture: fictional reference | test
2026-12-03 | TEST | T1-T6 | pass | one target, verified row | test
2026-12-03 | NOTE | D4 | author: dots read fine alone | advisory | test
2026-12-03 | NOTE | L1 | outsider asked "what n is small enough?"; author: the rule says near 100 | advisory | test
2026-12-03 | NOTE | reviewer-notes | Gate 4 concern added (eigenvalue type) | cold read | test
