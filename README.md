# treehouse

A local dashboard for paper projects run with the
mentor skills in Claude Code. Version 0.1.0, for the
file format of mentor 8.1.

treehouse shows every project on one page: its phase, the 21-day countdown
of phase 1, the decision point, the five gates and the one next action.
Each project page draws the hypothesis tree with each leaf's state, lists
the log, traces every figure to its data and script, and shows the cold-read
and gate reports.

The interface is built with [kitDesign](https://github.com/jiewenTsai/kitDesign)
(its components, typeface and layout), with treehouse's own logo and colour
through `kit_brand()`. Install it first:

```r
remotes::install_github("jiewenTsai/kitDesign")
remotes::install_github("<account>/treehouse")
```

**It only reads.** The mentor skills, run in Claude Code, are the only
writers of a project's files. treehouse refreshes when those files change.

## One project, one folder

A project is the folder Claude Code works in. Bind it once:

```r
treehouse::add_project("/path/to/paper-folder", "short name")
treehouse::run_app()
```

or use "Open project" on the home page. Folders can live anywhere. The list
of bound folders is kept in `~/.treehouse/projects.yaml`; nothing is added
to the project folder. A folder with no `plan.md` yet shows as not started;
a moved folder shows as not found (`relocate_project()` points it to the new
place, `remove_project()` unbinds it and leaves the folder alone).

## What it reads

| File | Used for |
|---|---|
| `plan.md` | phase and start date, decision point, gate table, the tree (sub-claims, leaves, kill leaf, objects) |
| `status.yaml` | each leaf's state, the next action (written by mentor 8.1+) |
| `log.md` | the log, and the lines that name each leaf |
| `figures/`, `report/figdata/` | figure tracing: data + script for a data figure, an editable source for a diagram |
| `paper/` | the draft files, `coldread-report.md`, `gates-report.md` |

plan.md wins when it and status.yaml disagree; the app lists each
disagreement on the project page.

## Try it

```r
# three made-up projects: explore day 6, a NARROW decision, the form phase
source("dev/demo.R")
```

The fixtures in `inst/fixtures/` are fictional: no real data, papers or
people.

## Not yet

- 0.2.0: buttons that run `claude -p` in the project folder (status, gates,
  cold read), on the user's own Claude subscription.
- 0.3.0: rendering the draft to Word from the app.
