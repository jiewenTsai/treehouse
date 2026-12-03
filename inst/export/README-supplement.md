# Supplementary materials: {{project}}

Packed {{date}}. Report version: {{version}}

This archive holds the code, the simulation or analysis output, and the
figures behind the manuscript. Every number in the manuscript comes from
a file in `report/`.

## Contents

- `report/`: the frozen analysis report.
  - `VERSION`: version, software versions, seeds, the runs that were made,
    and md5 sums of the key result files.
  - `CHECKS.md`: the checks run on each result, with pass or fail.
  - R scripts, result tables (`.csv`), and the data used for each figure.
- `figures/`: the figure files used in the manuscript.
- `MANIFEST.tsv`: size and md5 of every file in this archive.

## Reproducing the results

{{reproduce}}

Run the scripts with the software versions listed in `report/VERSION`.
To check that a file is unchanged, compare its md5 with `MANIFEST.tsv`
(for example `tools::md5sum("report/results/summary.csv")` in R).
