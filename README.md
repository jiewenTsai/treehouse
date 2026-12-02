# treehouse

A local dashboard for paper projects run with the
mentor skills in Claude Code. Version 0.1.1, for the
file format of mentor 8.1 (WITHDRAW lines from 8.1.2).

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

or use the home page: bind an existing folder, or start a new project (an
empty folder is made and bound; Claude Code then writes plan.md in it).
Folders can live anywhere. The list of bound folders is kept in
`~/.treehouse/projects.yaml` (with a backup of the previous version), and
what you last saw of each project in `~/.treehouse/seen.yaml`; nothing is
added to the project folder. A folder with no `plan.md` yet shows as not
started; a moved folder, or one on a drive that is not connected, shows as
not found. "Manage this project" renames it, points it to a new place or
removes it from the list. treehouse never deletes a file.

## What it reads

| File | Used for |
|---|---|
| `plan.md` | phase and start date, decision point, gate table, the tree (sub-claims, leaves, kill leaf, objects) |
| `status.yaml` | each leaf's state, the next action (written by mentor 8.1+) |
| `log.md` | the log, and the lines that name each leaf; lines taken back by a WITHDRAW line are greyed out |
| `figures/`, `report/figdata/` | figure tracing: data + script for a data figure, an editable source for a diagram |
| `paper/` | the draft files, `coldread-report.md`, `gates-report.md` |

plan.md wins when it and status.yaml disagree; the app lists each
disagreement on the project page.

## Running for weeks

treehouse is meant to stay open. It re-reads only the projects whose files
changed, checks every 30 seconds when no browser is open, and a page whose
server restarted reloads itself onto the same project and tab. While a
project's files changed in the last 15 seconds, its card says Claude is
writing and disagreements between files are held back.

To start it at login and restart it if it stops:

```r
treehouse::install_service(port = 8790)   # macOS, Linux or Windows
treehouse::service_status()
treehouse::uninstall_service()
```

Fonts (DM Sans, Noto Sans TC, JetBrains Mono; SIL OFL) are bundled, so the
page loads nothing from the internet.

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
