# CHECKS  report v0.1 (not frozen)
Fixture: fictional project for treehouse tests. No real data, papers or people.

| Leaf | Check | Value | Holds | Date | Source |
|------|-------|-------|-------|------|--------|
| 2a | alpha replicates parent's .82 within .02 | .818 | yes | 2026-12-02 | leaf-2a.R |
| 2a | polychoric matrix positive definite | min eigenvalue .395 | yes | 2026-12-02 | leaf-2a.R |
| 2a | one-factor WLSMV model converges, no negative residual variance | converged; min residual .406 | yes | 2026-12-02 | leaf-2a.R |
| 3a | both forms same week; missing <= 5%; short form first | - | not yet (keying, 112 of 150) | - | - |

Leaf 2a verdict: passed (direction only). omega_ord minus alpha = .052, 95% bootstrap interval [.046, .061], above 0. File: leaf-2a-omega-alpha.csv.
Data: data-fall.csv is simulated by make-data-fall.R (set.seed 20261201), a stand-in for the fall administration.
