# treehouse

A local dashboard for paper projects run with the
mentor skills in Claude Code. Version 0.24.1, for the
file format of mentor 8.1 to 8.11 (WITHDRAW lines from 8.1.2, the adversarial report from 8.2,
the writing language and returned Word from 8.4, a new conversation per phase from 8.5,
manuscripts from elsewhere and review rounds from 8.6, rigor, SKIP lines and object cards
from 8.7, archives and tidy from 8.11).

treehouse shows every project on one page: its phase, the 21-day countdown
of phase 1, the decision point, the five gates and the one next action.
Each project page opens with the flow from start to end, then lists the
hypothesis tree with each leaf's state, shows the report, its tables and
figures (each traced to its data and script), shows the draft itself in
each language, and takes back the Word file you edited.

The interface is built with [kitDesign](https://github.com/jiewenTsai/kitDesign)
(0.11.0 or later: its components, typeface and layout), with treehouse's own
logo and colour through `kit_brand()`. The chat side panel, its turns and
summary card, the file diffs, the usage meters, the notices with a fix
button, the polling timers and the file caches are kitDesign's; treehouse
keeps only the dark colours for them. The tree drawing, the report tables and
the raw plan.md and tests.md are computed only when their detail is opened,
and the checks on a project's files run once per change of those files, for
all browser tabs together.

## Install

One line. It installs R when R is missing or too old, then treehouse and
the packages it needs, puts two shortcuts on the desktop (**treehouse**
opens the app; **treehouse 更新** runs this installer again, so after an R
upgrade it moves treehouse to the new R), installs the mentor skills
into `~/.claude/skills` when none are found, and checks the computer for
Claude Code, Quarto and the mentor skills. Running it again is safe.

**Windows**: open PowerShell (Win+X) and paste

```powershell
irm https://raw.githubusercontent.com/jiewenTsai/treehouse/main/windows/install.ps1 | iex
```

or download `windows/install.bat` and double-click it.

**macOS**: open Terminal and paste

```bash
curl -fsSL https://raw.githubusercontent.com/jiewenTsai/treehouse/main/unix/install.sh | bash
```

**Ubuntu**: open a terminal (Ctrl+Alt+T) and paste

```bash
wget -qO- https://raw.githubusercontent.com/jiewenTsai/treehouse/main/unix/install.sh | bash
```

**Any system with R already**: in R, paste

```r
source("https://raw.githubusercontent.com/jiewenTsai/treehouse/main/install.R")
```

### Release or main

By default the installer and the update shortcut install the latest
[release](https://github.com/jiewenTsai/treehouse/releases): a new version
arrives only when one is published. To follow the main branch instead,
every change as soon as it is pushed:

```r
treehouse::treehouse_channel("main")      # then double-click "treehouse 更新"
treehouse::treehouse_channel("release")   # back to releases
```

or choose it at install time: `Sys.setenv(TREEHOUSE_CHANNEL = "main")` in R
before `source()`, `$env:TREEHOUSE_CHANNEL = 'main'` in PowerShell before
`irm`, or `... | TREEHOUSE_CHANNEL=main bash` on macOS and Ubuntu. The
choice is kept in `~/.treehouse/channel`.

A mentor installed with `/plugin install` is found too, and the chat
passes it to Claude. `treehouse::treehouse_install_mentor()` installs or
updates the mentor skills from GitHub (old copies go to
`~/.treehouse/backup/`); the update shortcut updates them as well when
treehouse installed them.

`treehouse::treehouse_check()` prints the check again;
`treehouse::treehouse_shortcuts()` makes the shortcuts again (after
installing a new R, for example). The chat needs
[Claude Code](https://claude.ai/code) signed in, and the mentor skills from
[mentor-skill](https://github.com/jiewenTsai/mentor-skill); the Word
output needs [Quarto](https://quarto.org).

**It only reads.** The mentor skills, run in Claude Code, are the only
writers of a project's files, whether Claude runs in a terminal or in
treehouse's chat panel. treehouse refreshes when those files change.

## One project, one folder

A project is the folder Claude Code works in. In the app, choose it by
clicking: every box that takes a folder has a **選資料夾…** button that opens
a folder list (home, Documents, Dropbox, the folders that already hold
projects, and the drives on Windows). Folders with a `plan.md` are marked as
mentor projects, and folders already bound are marked too. A path can also
be pasted. Each card shows its folder's full path with a copy button, and
its **⋯** menu opens the folder, renames the project, points it at a moved
folder, or removes it from the list. Removing never touches the folder.

On macOS the folder list leaves out Desktop and Downloads: reading them
makes the system ask for permission, and the app would wait for the
answer. Paste such a path instead.

Or bind it in R:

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
| `plan.md` | phase and start date, decision point, gate table, the tree (sub-claims, leaves, kill leaf, thresholds, objects), the writing language, the rigor |
| `status.yaml` | each leaf's state, the next action (written by mentor 8.1+) |
| `log.md` | the log, and the lines that name each leaf; lines taken back by a WITHDRAW line are greyed out; SKIP lines (skipped steps) and the framing chosen |
| `figures/`, `report/figdata/` | figure tracing: data + script for a data figure, an editable source for a diagram |
| `report/objects/` | object cards: tables, equations (derivations), algorithms and code listings, with caption, note and leaf |
| `author-notes.md` | your notes to Claude and its answers (the 意見 tab) |
| `placement.yaml` | where each figure, table, formula, algorithm and code listing goes (body, appendix, off) |
| `framings.md` | the ten framings and the candidates, written by mentor-framing |
| `paper/` | the draft files and their translations, `adversarial-report.md`, `coldread-report.md`, `gates-report.md`, `returned/` |
| `source/`, `reviews/` | a manuscript from elsewhere; the rounds of review, each with `revision-map.md` and `response.md` once written |

plan.md wins when it and status.yaml disagree; the app lists each
disagreement on the project page.

## The flow

Each project page starts with the flow, from creating the folder to
removing the project from treehouse:

| Part | Steps |
|---|---|
| Start | create the folder; the idea: talk it over with Claude and choose a framing |
| 1 Explore (up to 21 days) | plan (parent, diff, tree, thresholds); Gate 1; kill leaf and decision point; the other leaves, report and figures, Gate 2; pyramid, Gate 3 (frozen) |
| 2 Form (1 day) | writing language; dots and skeleton read; paragraphs; adversarial pass; cold read and Gate 4; assemble Word |
| 3 Refine (about a week) | you edit the Word file and hand it back, Claude merges and polishes; Gate 5 and submit |
| End | archive, or remove the project from treehouse (the folder stays) |

The tree comes before the figures: a figure is the result of a leaf.

A step is ticked when the files show it is done (a framing chosen, a top
and a kill leaf in plan.md, a gate passed, a file in `paper/`). The first
step not done is marked ▶ and its button is highlighted.

Not every paper needs every step. **嚴格度** above the steps sets plan.md's
Rigor line: 嚴格 (a top journal), 標準 (a journal or a full conference
paper; the default) or 輕量 (a conference abstract, a short paper). Steps
that the level leaves optional are tagged 選填 and have **跳過**: you give a
one-line reason and treehouse appends a SKIP line to log.md; **恢復** takes
it back with a WITHDRAW line. Gate 1 and the kill leaf are required at every
level. An optional step you passed over (a later step is done) is not
marked ▶. Auto-run runs optional steps too; skip one first if you do not
want it. With several treehouse windows open, only one sends the next step.

| Step | 嚴格 | 標準 | 輕量 |
|---|---|---|---|
| the idea (framing) | 選填 | 選填 | 選填 |
| the other leaves, Gate 2 | | | 選填 |
| pyramid, Gate 3 | | | 選填 |
| dots and skeleton read | | 選填 | 選填 |
| adversarial pass | | 選填 | 選填 |
| cold read, Gate 4 | | | 選填 |
| you edit, Claude polishes | 選填 | 選填 | 選填 |
| Gate 5 | | | 選填 | **執行** opens the chat panel and
sends that step's request to Claude, who runs mentor; a step already done
has **再做一次**. The gates ask Claude to run mentor-testing in a subagent,
a fresh context that sees only the project files. "The idea" only fills the
chat box, for you to finish. "Assemble Word" goes to the export tab,
"hand back" to the draft tab, and "End" opens the project dialog.

A new project (**＋ 開新專案** on the home page) opens on its flow.

## The hypothesis tree

The tree is a list: the top, each sub-claim under it, each leaf under its
claim. Every line has a light (not run, running, passed, failed,
inconclusive, described, dropped), and a leaf shows its object (→ Figure
1). A leaf opens to its full test, its threshold, its object, the log lines
that name it, and two buttons: **跑這片** sends it to Claude, **改這片**
fills the chat box for you to say what to change. A static picture of the
tree is kept below the list as an overview.

Each sub-claim and leaf also shows the draft heading it sits under. The
headings follow the tree (mentor's rule): under Theory and Results one
`##` per sub-claim with `{#claim-2}`, one `###` per leaf with `{#leaf-2a}`
when a sub-claim shows two or more leaves, in tree order; a heading names
a topic and the verdict is its first sentence; at most one body figure or
table under a lowest heading. When the draft does not match, a notice
above the tree lists each place (file and line) and a button asks Claude
to fix the headings: it lists the changes first and edits the draft only
when you agree. The pyramid table in plan.md is checked against the
printed headings too.

## Objects

A leaf is shown by one object. The report tab lists five kinds:

| Kind | Traced when it has |
|---|---|
| figure | an image, plus data and a script, or an editable diagram source |
| table | its CSV and the program that writes it (or a table in the draft) |
| equation (a derivation) | the steps, and a program that checks the result |
| algorithm | the steps, and the program that runs it |
| code listing | a file in the project, and lines that still exist |

Besides figures, each object is a card in `report/objects/<label>.md`
(`tbl-`, `eq-`, `alg-`, `code-`): a YAML header with `kind`, `caption`,
`note`, `leaf`, `source` and `script`, and the derivation (LaTeX) or the
steps in the body. A figure may have a card too, for its caption, note
and leaf. The note is shown under the object as APA prints it (*Note.*);
an `apa-note` in the draft is shown as well. A derivation can be a leaf of
its own: its test is the derivation, and its check a numeric or symbolic
one.

Under each figure, table, formula, algorithm and code listing, **放哪裡** sets where it goes: 正文
(the body), 附錄 (the appendix) or 收掉 (left out of the paper; it stays in
`report/`). The choice is saved in `placement.yaml` at the top of the
project, one `label: main | appendix | off` per line, and Claude makes the
paper match it. Next to the buttons treehouse shows where the draft has the
object now, and marks the ones Claude has not moved yet. An object needs a
label to be placed: a table, algorithm or code listing in the draft without
one shows how to add it (`::: {#tbl-x}`, `::: {#alg-x}`, `::: {#lst-x}`, or
an anchor line `[]{#x}` just before a table that follows another table).
treehouse reads only the parts `paper/main.qmd` includes.

## Where files go

mentor's `references/files.md` fixes where every project file goes and in
what form (plan.md's header and gate table, log lines, the report and its
VERSION, object cards, the draft). treehouse reads those places and
nothing else. When a project keeps files elsewhere (a report under
`02_inputs/report/`, gate reports in a drafts folder, images outside
`figures/`), keeps backup copies (`plan.md.bak_…`, `_backup_r15/`,
`ROUND16_CHANGES.md`, `CHECKS_v20261204b.md` beside `CHECKS.md`), or lets
plan.md or tests.md grow past 300 lines, the start and log tabs say
**這個專案該整理了** and list each item, with **請 Claude 整理**: Claude
lists the moves for you to confirm, then moves replaced plan and test
text to `plan-archive.md` and `tests-archive.md` and the rest to
`archive/<date>/`, deletes nothing, and logs it.

Claude never needs a backup copy: before each turn treehouse keeps the
text of the project's files, and after it, the old text of each file the
turn changed. In the chat, every changed or removed file has
**還原成這輪之前**; what is there now is kept first, so a restore can be
undone too.

## Math

LaTeX in the draft, the report and Claude's replies is drawn as math:
`$...$` inline, `$$...$$` for display, `\tag{}` numbers kept. MathJax comes
with the mathjaxr package, so nothing is fetched from the internet; without
it the TeX shows as written. A symbol typed as plain text or Unicode
(`c_ik`, a Greek letter with `_i`) is shown as math on the draft tab too,
but Word and PDF will not set it; the tab lists those lines with a button
that asks Claude to write them as LaTeX.

## Notes to Claude

The **意見** tab is a board of sticky notes: write what you want changed or
kept, and press 貼上. Notes go to `author-notes.md` in the project. Claude
reads that file at the start of every turn, does each open note or says
why it cannot, writes its answer under the note, and marks it 已處理,
無法處理 or 長期照做. A 長期照做 note (「以後摘要不超過 200 字」) is a
standing rule for all later work. 再說一句 opens a note again with a
follow-up; a note Claude has not answered can be deleted. The tab shows how
many notes are open. mentor's gates check the notes: open ones block Gates
4 and 5.

## Languages

plan.md's `Writing language:` is the language the draft is written in
(older projects: `Manuscript language:`). The output language is chosen
when the Word file is made. The draft is `paper/main.qmd`; another
language is a translation beside it, `paper/main.<code>.qmd` with its own
parts (`<part>.<code>.qmd`), so both use the same figures, references and
extensions. When one is missing, the export tab has a button that asks
Claude for it. The draft tab can show either version.

## Handing back the edited Word

In phase 3 you edit the Word file. On the draft tab, choose it under
**交回你改過的 Word**: treehouse saves it in `paper/returned/` with a time
stamp and converts it to markdown beside it with Quarto's pandoc (tracked
changes kept as marks). **請 Claude 併回稿子** then asks Claude to merge your
edits into the qmd files; it stops on any edit that changes a claim, a
number, a citation or the tree. Assemble a new Word file after that. This
is one of the places where treehouse writes into the project folder, and
only when you hand a file in.

## A manuscript from elsewhere, and reviews

On the start tab, **從現有稿子開始** takes a manuscript written outside
treehouse (PDF, Word, .md or .txt) into `source/`, a Word file with a
markdown copy beside it. Two buttons follow: **反向工程** asks mentor to
rebuild the plan and the tree from it (Draft mode: every field marked
inferred, figures and tables hung on leaves, leaves with no object listed
as missing verification, the top left to you), and **只改文字** asks for a
polish in your voice, then Reader and Opponent runs in new contexts and a
cold read, with no plan.md.

When the reviews come back, put the editor's letter and the reviews under
**審稿回來了** on the phase 3 tab (or on the start tab, for a manuscript
from elsewhere). They go to `reviews/round<N>/`: the open round, or a new
one once the last round has its `revision-map.md`. **整理審查意見** asks
mentor's Revision mode to map every comment onto the tree and stop; you
decide each row in `revision-map.md`; **照我的決定改稿、寫回覆信** then runs
the analyses, changes the text, checks it and writes `response.md`.

## Running for weeks

treehouse is meant to stay open. It re-reads only the projects whose files
changed (every 5 seconds; `report/old/`, `report/estimates/` and
`archive/` are not listed), checks every 30 seconds when no tab is in
front, draws a part of the page again only when its content changed, and
a page whose server restarted reloads itself onto the same project and
tab. Idle, it uses about 2% of one core with its tab in front and under
1% behind. Before and after each turn it notes the project's files to show
what Claude changed; files unchanged since the last turn are not read
again, and folders that hold only old or raw files are not walked. The
chat draws the last 10 turns, each read once; older ones on request. While a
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

## Talking to Claude from treehouse

The **和 Claude 對話** panel sends a message to Claude Code (`claude -p`) in
the project folder, on your own Claude subscription: it uses the Claude
Code installed on this computer and its login, so there is no separate
sign-in. On a new computer, run `claude` once in a terminal and log in (or
set `ANTHROPIC_API_KEY`). When Claude Code is not logged in, the turn says
so and has a button that opens a terminal for `/login`. Claude can read the
skills' own reference files and templates, which sit outside the project
folder, and a `literature/` folder kept one or two levels above the
project. It is a side panel, not
a tab: it sits on the left, and the round button at the bottom left opens it on any page, so the
tree, the log or the paper stay in view while Claude works. On a wide
screen the page makes room for it; on a narrow one it covers the page. ↔
makes it wider, ✕ closes it, and the browser remembers both. It talks
about the project chosen at the top (on the home page, click a card to
change it). While it is closed, the round button says when Claude is
working and when it has finished. Under its title the panel shows the
model, the effort level and how much of the context window the
conversation fills, with a bar that turns yellow at half and red at 80%.
Below it is the subscription's weekly use (and the five-hour use, when
Claude Code reports it), with its reset time. The figure comes from the last
turn of any project and is updated with every turn. A conversation that
fills its context is compacted automatically (`--autocompact auto`), and the
turn says so.
The answer streams in, and
each turn ends with what it changed: the files (with a diff), new log lines,
leaf states that moved, and what it cost.

What Claude may do is set by command-line flags, not by asking it:

| | |
|---|---|
| Always | read and edit files in the project folder; use skills; start subagents, which get the same limits (mentor's adversarial pass uses them); read-only commands such as `ls` or `find` inside the folder |
| Only when you allow it | other commands (`Rscript`, `git`), and the web unless you turn it on in the settings |
| Never | files outside the folder; connectors (mail, calendar, Notion) |

A refused command is listed under the turn with a button, **允許一次再試**,
that allows exactly that command for one turn and asks Claude to go on. A
script of several lines is allowed line by line (comment lines are skipped).
Claude Code refuses `cp` with an option (`-p`, `-r`, `-R`) even when it is
allowed, so such a call has no button; Claude copies folders with a short R
script (`file.copy(..., recursive = TRUE, copy.date = TRUE)`) instead.

Long runs (a simulation, a slow `Rscript`, a `quarto render`) would stop when
Claude's turn ends, so Claude hands them to treehouse instead: it ends its
reply with a line `treehouse-job: Rscript analysis/x.R`, and treehouse runs
that command in the project folder on its own. It keeps running when you
close the window. The panel shows what runs, with a button to stop it. When
it ends, treehouse sends Claude the exit status and the last lines of the
output, and Claude carries on. treehouse runs only `Rscript` and `quarto`
commands this way, and only when R is allowed in the settings or you
allowed that exact command; otherwise the turn shows a **在背景跑** button.

Each step on a phase tab shows how its last run went: 執行中, 完成 (通過 for a
gate), 關卡沒過, or 跑完了，還沒完成 when Claude stopped to ask you something.
Click a yellow or red tag to open the chat. The **自動接續** switch above the
steps sends the next step when one is done. It stops when a step is not done
yet (Claude is waiting for you), when a call was refused, at steps you start
yourself (the plan, the writing language, Word), and after six turns in a row.

Claude ends each reply with a short block that treehouse draws as a card at
the end of the turn: 通過, 沒過, 完成 or 等你決定, one line on what came out,
the question for you, one button per option, and its suggestion. Pressing an
option sends it as your answer. Auto-run stops on a card that waits for you.

**🌐 開放遠端操作** opens the project's chat to Remote Control: treehouse starts
the same conversation, with the same tools and the mentor plugin, as a
background Claude Code session named `th-<project>`, so you can carry on from
another computer (the Code tab of the Claude desktop app), the Claude phone
app, or claude.ai/code in any browser. The chat here locks until you press
**收回到 treehouse**, which stops that session and carries on here from what
was said remotely. The computer and treehouse must stay on. A folder
Claude Code has not trusted yet cannot start in the background: open it once
with **在終端機接著做** and accept the trust prompt.

Skills work by asking in words or by typing `/skill-name`; the panel lists
the skills the last turn could use. Claude Code's own commands (`/clear`,
`/model`, `/compact`) do not: the panel has a button for a new
conversation, and the model and effort are in its settings. For the whole
of Claude Code, **在終端機接著做** opens a terminal in the project folder
that resumes the same conversation (`claude --resume`). The terminal
session uses your usual Claude Code settings, not the panel's limits.
What is said there does not show in the panel; the files it changes do.

- The `claude` process belongs to the treehouse server, not to the page.
  Reloading the page, or opening a second tab, shows the same turn. Each
  turn is kept in `~/.treehouse/projects/<project>/runs/`. If the app
  restarts in the middle of a turn, that turn is marked as interrupted.
- One turn at a time per project. If the folder changed in the last 15
  seconds and not through this chat (Claude may be writing from a
  terminal), treehouse asks before sending.
- The chat only works when the page is opened from this computer
  (`127.0.0.1` or `localhost`); a connection from another website is
  refused, so a web page cannot drive Claude through treehouse.
- `--restricted` ignores your `~/.claude` settings, so treehouse passes
  the skills along itself: the mentor plugin folder you name in the chat
  settings, and copies of the skills in `~/.claude/skills`.
- A new phase starts a new conversation: the first message sent after the
  project moves to the next phase does not resume the old session, and
  Claude picks up from status.yaml, plan.md and the end of log.md. A
  failed gate that sends the project back keeps the conversation. Turn it
  off with `set_chat_config(phase_chat = FALSE)`.
- A conversation past 150,000 tokens (or 60% of the model's window)
  starts afresh on the next message, whatever the phase: past that size
  Claude follows its own old replies, costs more each turn and finds the
  point less well. The new one is told, unseen, what the last turn asked,
  found and left open.
- The gate steps ask Claude to run mentor-testing in a subagent on Sonnet,
  with the list of files changed since the gate last ran, so a rerun
  checks only what is open.
- Settings live in `~/.treehouse/config.yaml` (`chat_config()`,
  `set_chat_config()`): the mentor plugin folder, the model, the effort, a spending
  cap per turn (default US$3), whether the web is allowed, and `phase_chat`.

## Packing a project

The "pack and export" tab (打包匯出) downloads a project as a zip file.
The project folder is only read.

| Package | What is in it | For |
|---|---|---|
| Review | every project file, a check sheet, a README, a manifest | the author, an adviser, a co-author |
| Supplement | `report/` and `figures/`, an English README, a manifest | a journal or OSF |

Hidden files and folders (such as `.git`) are left out. `MANIFEST.tsv`
lists the size and md5 of every file, so a reader can tell that nothing
changed on the way.

The check sheet (`CHECKLIST.md`, made by `check_sheet()`) lists what a person should check
before trusting a draft. Parts of it are filled in from the files:

- every decimal and percentage in the manuscript, and where it was found
  in `report/` or `plan.md` (or that it was not found);
- the md5 sums in `report/VERSION` against the files now;
- every citation key with the sentence that uses it and its `.bib`
  entry, and keys missing from the `.bib`;
- from `log.md`: when thresholds were set, when the tree was frozen, the
  first result, and any REREAD or threshold change after a result;
- sentences with strong words (prove, always, clearly);
- the manuscript's headings, for an oral check of each section.

A found number only means the value appears in a report file; the
author still opens a few to see that it is the same quantity. Checking
the method itself and reading the cited sources stay with the author.

Before sharing a supplement, take out any data in `report/` that may not
be made public; the tab warns when `report/data/` or `report/raw/` has
files.

## Word

The same tab assembles `paper/main.qmd` and the files it includes into
a Word file (`assemble_word()`). It copies the project to a temporary
folder and renders there with Quarto, so the project folder is not
changed. Problems that Quarto reports (a missing citation, an image it
could not read) are listed under the button.

Figures and tables go one per page (the default), or in the text, each
right after the paragraph that first mentions it (`@fig-…`, `@tbl-…`).
The choice starts from `main.qmd`: the apaquarto option
`floatsintext: true` means in the text. The tab has a switch for each
download, and it does not change `main.qmd`.

The format follows the chosen main file (`word_format()`). The tab also
shows plan.md's writing language and warns when `main.qmd`'s `lang` does
not match it:

| `main.qmd` | Format |
|---|---|
| `lang: zh-TW` (any `zh`) | 教育心理學報中文稿 |
| `format: apaquarto-docx` | APA 7 with apaquarto; one per page goes after the references |
| anything else | plain Word |

A Chinese manuscript gets the journal's layout: A4, its margins, 12 pt
新細明體 and Times New Roman, single spacing, page numbers at the top
right; tables with three horizontal lines and no vertical ones; title,
摘要 and 關鍵詞 on the first page and the English title, Abstract and
Keywords on the last; headings numbered （一）, 1., （1）; figures and
tables before the references, one per page, or in the text, with the
number and title above;
citations such as （林小雨、陳大川，2021） and 林小雨與陳大川（2021）;
Chinese references first, by stroke count, each followed by its English
version in [ ]. It needs these fields in `main.qmd`:

```yaml
title: "中文篇名"
abstract: "中文摘要"
keywords: [關鍵詞一, 關鍵詞二]
title-en: "English title"
abstract-en: "English abstract"
keywords-en: [keyword one, keyword two]
lang: zh-TW
```

and, in the `.bib` file, the English version of each Chinese reference in
its `note` field. Details and the source of each rule are in
`inst/word/README.md`.

- Quarto: treehouse uses `QUARTO_PATH`, the `quarto` on the PATH, or the
  copy that comes with Positron or RStudio, the newest it finds
  (`quarto_bin()`). Nothing has to be installed beyond one of those.
- apaquarto: when the app creates a project folder, it downloads the
  newest apaquarto into `paper/_extensions` (`add_apaquarto()`). The
  paper keeps that version, so every machine renders it the same way. A
  project bound from an existing folder gets a "download apaquarto"
  button in the tab. A Chinese manuscript does not need it.

## Try it

```r
# four made-up projects: explore day 6, a NARROW decision, the form phase,
# and the same form-phase paper in Chinese
source("dev/demo.R")
```

The fixtures in `inst/fixtures/` are fictional: no real data, papers or
people.

## Not yet

- The chat on Windows (it uses `claude.cmd` through `cmd.exe`) and anything
  on Ubuntu: not yet run there. On Windows the installer, the update
  shortcut and the check have run.
- PDF output.
