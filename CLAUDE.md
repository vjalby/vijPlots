# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Overview

**vijPlots** is an R package / jamovi module: a `ggplot2` wrapper providing point-and-click
statistical plots inside [jamovi](https://www.jamovi.org). It ships 15 analyses, available in
jamovi's **Plots** ribbon tab: `histogram`, `boxplot`, `raincloud`, `scatterplot`, `barplot`,
`barchart`, `lollipop`, `qqplot`, `piechart`, `mosaic`, `likertplot`, `mrfrequencies`,
`mrcrosstabs`, `linechart`, `areachart`.

Three more analyses — `principal` (PCA), `corresp` (Correspondence Analysis), `multcorresp`
(Multiple Correspondence Analysis) — still ship in the package but are hidden from the ribbon
(`hidden: true` in `jamovi/0000.yaml`, see that file's "analyses" section): they were transferred
to a separate **vijMulti** module and are kept here only so documents created before the transfer
keep working. Don't add them to menus/README/docs as active features; do keep their `.b.R`/
`.a.yaml`/`.u.yaml`/`.r.yaml` and tests working, since old `.omv` files still call them. They're
slated for eventual removal, so don't spend effort on refactoring/polish/syncing them with vijMulti
(e.g. audit "by design" comments, style cleanups) — fix only what breaks old documents.

### Target jamovi version

Development now targets jamovi's **current** channel (28.2), having moved off the **stable**
channel (2.7.37) referenced in older notes/commits. As of jamovi 28.1, the bundled `jmvcore` no
longer calls the deprecated `ggplot2::element_line(size = ...)`, so the "The `size` argument of
`element_line()` is deprecated" warning that used to be expected/ignorable on 2.7.37 should no
longer appear — if it does show up again, treat it as a real regression, not a known non-issue.
The same warning showed up when running the tests, from the `jmvcore` installed in the R library
(2.7.7, which still calls `element_line(size = ...)` in `jmvcore::theme_default()` while rendering).
It disappeared once that library was updated to `jmvcore` 28.3 (2026-10-26): `test-likertplot.R` now
runs with 0 warnings. So if it comes back in the tests, first check `packageVersion("jmvcore")`.

**jamovi 29 (pre-release 29.0.0.0, jmvtools 29.0; checked 2026-12-19).** `/Applications/_Applications/jamovi.app`
(the `jamovi_home` option) is now jamovi 29, `jamovi28.app` is 28.21. R 4.6.2 (28: 4.6.0), ggplot2 4.0.5
(4.0.3), S7 1.0.1, rlang 1.3.0, still jmvcore "28.3" (another build). vijPlots 1.5.1.0 works there without
any code change: built in a temporary copy, 1648 tests passed with jamovi 29's R, 0 warnings, the 284 visual
snapshots unchanged, generated `R/*.h.R`/`inst/` identical. In the interface, only `barplot`'s panel
was opened (no plot drawn).
- **A jamovi 28 `.jmo` doesn't work on 29, nor the reverse:** jamovi marks a module "incompatible" when its
  `rVersion` differs (exact match, `4.6.0-arm64` vs `4.6.2-arm64`). One `.jmo` per version is needed, and
  both get the same default name: use `--jmo` (see "Building and testing for jamovi 2.7") to keep both.
- **jamovi 29's `jmv` ships about 60 packages fewer** (`ggstats`, `forcats`, `hms`, `ca`, `patchwork`,
  `Hmisc`, `gridExtra`...). The compiler knows it and bundles `forcats`, `ggstats`, `hms`, `patchwork` with
  vijPlots (and will bundle `ca` with vijMulti, which declares it). The `.jmo` still shrinks, 11.2 -> 7.9 MB:
  haven 2.6.0 no longer pulls in `readr`/`vroom`/`tzdb`/`bit64`/`bit`/`clipr`.
- **`jmvtools::install()` fails with "spawn node ENOENT"** with jmvtools 29.0 (its `esbuild-wasm` starts
  `node` by name, and the one bundled in the `node` package isn't in the PATH; `prepare()` is fine). **Fixed in
  jmvtools 29.3** (jamovi commit `290ef03`, 2026-12-19; needs `node` >= 1.4): checked by building a copy with that
  commit applied to 29.0, without the workaround. With 29.0 only, run first:
  `Sys.setenv(PATH = paste(dirname(node:::node()), Sys.getenv("PATH"), sep = ":"))`.
- Visual snapshots with jamovi's R: `vdiffr` from the local library segfaults (linked to the system's R);
  use a copy whose `libR.dylib` path is changed with `install_name_tool`.

## Working style

Never start or propose a parallel session or a git worktree for vijPlots work (user's rule,
2026-10-17): do everything in the current session, on `main`, in the main checkout.

Never run `git commit` (nor amend, reset or push) in vijPlots (user's rule, 2026-10-19): leave
changes in the working tree, the user commits themself. At most, propose a commit message.

Before editing code or YAML, show the planned changes (excerpt or diff, per file) and wait for
the user's go-ahead (user's preference, 2026-10-17). Simple actions the user asks for directly
(deleting a named file, running tests) don't need this step. Nor does `CLAUDE.md` itself: edit it
without asking (user's preference, 2026-11-03).

## Commands

```r
devtools::load_all(".")                                   # load the package for interactive dev
devtools::document()                                       # regenerate man/ from roxygen comments — stubs only (empty @param text); man/ isn't tracked in git and isn't actively maintained, since vijPlots is used via jamovi's GUI, not `?fun`
jmvtools::prepare()                                         # regenerate R/*.h.R from jamovi/*.yaml after editing options
jmvtools::install()                                         # build & install the .jmo into a local jamovi (requires options(jamovi_home=...), see build.R)
```

`inst/` (and `R/*.h.R`) are fully build-generated — regenerated wholesale by `jmvtools::prepare()`/
`jmvtools::install()`. Don't fuss over preserving, restoring, or diffing uncommitted changes under
`inst/` before running either command: `jmvtools::prepare()` has been observed to delete files
there outright (e.g. `inst/i18n/fr.json`) as part of its regeneration pass rather than just
overwrite them. If you need to keep in-progress edits to a tracked file under `inst/`, commit or
copy it out *before* running `prepare()`/`install()`, since anything lost this way isn't
recoverable from the working tree afterward.

**Releases.** The user handles the version/date/README/NEWS changes and the example files
(`data/*.omv`) themself, then commits "Version X.Y.Z". Before that, `DESCRIPTION` goes from the
4-part dev version to `X.Y.Z` (in sync with `0000.yaml`'s `version:` and date), and the `.jmo` is
rebuilt. After the release commit, remind the user to create a git tag, prefixed with `v`
(`v1.3.3`, `v1.4.0`): a plain lightweight tag, not an annotated one (user's choice, 2026-10-16 —
`v1.3.3` itself is annotated, but don't redo it): `git tag vX.Y.Z <commit>` then
`git push origin vX.Y.Z`. vijPlots 1.4.0 was released on 2026-11-08 (tag `v1.4.0`, commit
`3058449`), 1.5.0 on 2026-12-13 (tag `v1.5.0`, commit `69a6515`). Development of 1.5.1 started
on 2026-12-17 (commit `b2b7ce5`): `DESCRIPTION` at `1.5.1.0`, `0000.yaml` at `1.5.1`.

Testing (testthat edition 3, run from the package root after `devtools::load_all(".")`):

```r
Sys.setenv(NOT_CRAN = "true")                              # required, see "Testing" below
testthat::test_file("tests/testthat/test-histogram.R")
testthat::test_dir("tests/testthat")
```

There is no CI workflow in this repo (no `.github/`) and no `renv`/`air.toml` — don't assume
either is present or run commands that depend on them.

**Building and testing for jamovi 2.7** (2026-11-07). jamovi 2.7.41 is installed next to jamovi 28
(`/Applications/_Applications/jamovi27.app`, renamed 2026-12-20). The compiler builds with the R of the jamovi given
as `--home` (2.7.41: R 4.5.0, ggplot2 3.5.2, jmvcore 2.7.35, rlang 1.1.6; ggstats 0.9.0 and ggrepel
0.9.6 come from jamovi's own `jmv` module, not from the `.jmo`). `jmvtools::install(home = ...)`
would overwrite the current version's `.jmo` (same default name), so call the compiler directly:
`system2(node:::node(), c(jmvtools:::jmcPath(), "--build", ".", "--home", "/Applications/_Applications/jamovi27", "--jmo", "vijPlots_X.Y.Z-jamovi2.7.jmo"))`
(dependencies go to `build/R4.5.0-arm64-macos`). The test suite can then run with jamovi 2.7's R
(`R_HOME=<app>/Contents/Frameworks/R.framework/Versions/Current/Resources`, `.libPaths()` = that
build dir + `<app>/Contents/Resources/modules/base/R` + `.../jmv/R`, `CI=true` since snapshots
can't match, `test_dir(package = "vijPlots", load_package = "installed")`). Known differences there,
not vijPlots bugs: `likertplot`'s Mann-Whitney p-values (R 4.6's `wilcox.test()` computes exact
p-values with ties, R 4.5 warns and uses the normal approximation; the tests' expected values are
R 4.6's), and an `is.ggproto()`
deprecation warning raised by ggh4x 0.3.0's `facetted_pos_scales()` in `mosaic` facets.

**Building for an older jamovi (28, 2.7): occasional, only for tests (user, 2026-12-20).** The user tests mostly in the
current version and doesn't distribute the `.jmo`s: at a release, jamovi takes the source from GitHub and builds the
module itself, for its current versions on the 3 platforms. So no need for `.jmo` names per version (recreated at each
build) or a build helper: `options(jamovi_home = "/Applications/_Applications/jamovi28")` (or `jamovi27`), then
`jmvtools::install()`, the other versions closed. Checked 2026-12-20 for 28 (`--build`): dependencies in
`build/R4.6.0-arm64-macos`, `R/` and `inst/` unchanged, 1668 tests passed with jamovi 28's R.

**The previous jamovi version (28 now) has its own modules folder, `jamovi_old`, on this Mac (2026-12-20).** All
versions share `~/Library/Application Support/jamovi/modules` (hard-coded), so a `.jmo` installed in one replaces the
others'. `jamovi28.app` (renamed) uses `~/Library/Application Support/jamovi_old` as a fake home: its modules and settings
are in `jamovi_old/Library/Application Support/jamovi`; links lead to the real Documents, Desktop, Downloads and
Library/Fonts. Set by three lines at the end of its `Contents/Resources/env.conf`: `HOME=` (read by the server),
`CFFIXED_USER_HOME=` (R engine), both with the full path, unquoted, then `JAMOVI_HOME=..`, **after `HOME`** (the server
also takes `HOME` for the app's folder: without it, no R engine, no analysis runs).
- `jamovi_old/LISEZ-MOI.txt` has these lines and the steps for the next version (29 becomes the old one when 30 is out:
  the folder name is generic on purpose, user's idea). Add the lines again after updating the old version. Never copy
  one version's `env.conf` to another: it holds `JAMOVI_R_VERSION`.
- macOS denies writing in the app to Claude: prepare the file, the user copies it with the Finder.
- Two versions can't run at once (shared Electron lock and caches, in `jamovi`): close 29 before installing in 28, and
  the reverse.
- `jamovi27.app` (2.7.41) has the same three lines, so it shares `jamovi_old` with 28 (user's choice: only for the last
  tests before dropping 2.7). A module installed in one replaces the other's: set `modules` aside during 2.7 tests.

**Dropping jamovi 2.7: planned, not decided (2026-12-19).** The user expects jamovi 29's release (28 becoming "solid")
to end module updates for 2.7. Advice given: keep 1.5.1 compatible with 2.7, as its last version, and clean up in the
next one, once confirmed. Nothing done yet.
- **Remove:** the `is.null(image[['setSize2']])` branches (16 analyses, `principal` included, and vijMulti's
  `principal`): `self$results$plot$setSize2(width, height, fixed_width, fixed_height)` alone. Tried in a copy on 15 of
  them: 75 lines fewer, all tests pass, snapshots unchanged. `qqplot`'s `is.null(qq)` (states of vijPlots <= 1.4.1,
  restored only by 2.7) and its test. `minApp` to 28.x in `0000.yaml`. The "Building and testing for jamovi 2.7"
  section and the other 2.7/ggplot2 3.5 remarks of this file. One `.jmo` fewer; 28 and 29 still need one each.
- **Keep:** the `vijHelpMessage()` texts (jamovi 28 has no help panel either); the explicit `decimal.mark` (see the
  `decSymbol` gotcha); `barchart`'s own points position (also needed for incomplete categories).
- **Becomes possible:** `type: Color` options (jamovi 28.14+) instead of the lists of `singleColor`/`lumpColor`; first
  check that old documents keep their color.

## Architecture

### Five files per analysis

Each analysis `<name>` (e.g. `histogram`) is defined by:

- `R/<name>.b.R` — the backend, an R6 class `<name>Class` (`inherit = <name>Base`) implementing
  `private$.init()` (sets the plot's pixel size, often dynamically from facet/group levels),
  `private$.run()` (validates required variables, prepares `plotData`, calls
  `image$setState(plotData)`), and `private$.plot(image, ggtheme, theme, ...)` (builds and
  `return()`s the `ggplot` object from `image$state`).
- `R/<name>.h.R` — **auto-generated by `jmvtools::prepare()` from the `.yaml` files below; never
  edit by hand.** Defines `<name>Options`, `<name>Results`, `<name>Base`, and the exported
  `<name>(...)` wrapper function that end users (and tests) call directly.
- `jamovi/<name>.a.yaml` — option definitions (types, defaults, permitted variable types).
- `jamovi/<name>.u.yaml` — UI layout (controls, `enable:` conditions referencing other options).
- `jamovi/<name>.r.yaml` — declares the result items (e.g. `plot`) that `self$results$<item>`
  refers to in the `.b.R`.

All 18 analyses are additionally registered in `jamovi/0000.yaml` (title, menu placement, `ns:
vijPlots`). To scaffold a new analysis, see `build.R` for the `jmvtools::addAnalysis(name=...,
title=...)` pattern used for the existing ones.

**Ribbon icon** (2026-11-28): `jamovi/icons/vijPlots.svg` (formerly `icon/vijPlots.svg`, the icon jamovi
itself bundles since 2.7.19), declared by `menuIcons: vijPlots: icons/vijPlots.svg` in `0000.yaml`
(key = the `menuGroup`; the `hidden` group needs none). This is jamovi's new procedure for module-supplied
icons, ignored until jamovi supports it. The SVG was hand-cleaned (5.6 KB -> 669 bytes, same look:
renders checked pixel-identical): plain shapes in the 74×44 `viewBox`, no transforms, no `DOCTYPE` or
editor metadata. Its colours are those jamovi gave it in its own copy (`client/assets/analysis-vijplots.svg`,
added 2026-01-30): blue `#879BD9`, red `#D98787`, green `#99BF9B` (the pie's yellow slice turned green),
close to the red/green of the other Plots icons (`#DE8787`, `#ABCCAB`), so the ribbon looks the same once
jamovi uses the module's icon (user's decision, 2026-11-28). Its filled style differs from the guidelines
(white fill, 2-4 unit strokes): kept, like jmvbar/jmvhist, flat fills too (their `#DE8787` border on
`#E39A9A` is barely visible). Lighter fills or coloured borders (as `comparePlots`) were considered: not done.
jamovi's first implementation (commit `f1db386`, 2026-11-28, after 28.19) won't show it yet: its
`analysetab.css` rule `[data-name="vijplots"]` (bundled icon) outranks the module's `--module-icon`
("jamovi's icons win"), and only the Analyses tab passes module icons, not `plotstab.ts` (vijPlots is
`category: plots`). Harmless, the two icons being identical; recheck when jamovi releases it. Checked on the 1.5.0 `.jmo` (2026-12-13, jmvtools 28.4): the compiler
keeps the `menuIcons` key in the module's `jamovi.yaml`, but doesn't copy `icons/vijPlots.svg` into the
`.jmo` (no SVG in it). Harmless for now; once jamovi uses module icons, rebuild with a jmvtools that
bundles the file and check the `.jmo` holds it. **Done with jmvtools 29.0 (2026-12-19):** the `.jmo` holds
`icons/vijPlots.svg`. In jamovi 29.0.0.0 the Plots tab passes module icons too, but the bundled
`[data-name=vijplots]` rule is still there (same specificity, later in the CSS), so jamovi's own copy is shown.

### Help pages (jamovi 29, undocumented; read from its code and tried 2026-12-19)

jamovi 29's "?" panel shows Markdown files shipped by the modules, third-party ones included. Nothing to
declare in the YAML: put them in `jamovi/docs/`, jmvtools 29.0 copies the folder to `docs/` in the `.jmo`
(older jamovi versions have no such panel). Tried with trial pages in a copy of vijPlots.
- **Files:** `index.md` (the module's "Overview"; without it the module is listed under "No help yet", though
  an analysis' own page still shows when it is selected) and `<analysis>.md`, name in lower case. Other pages
  (jmv: `topics/*.md`) are reached by relative links only. The list is built from the analyses (translated
  titles and `menuGroup`s, `hidden: true` ones left out); one without a page is listed too, and gives "No help
  is available for this analysis yet".
  It follows the order of `0000.yaml`, with `menuGroup` as its only headings (`menuSubgroup` is ignored): so the
  analyses of a same subgroup are kept together there (2026-12-19; the ribbon menu doesn't depend on it).
  It shows each `title`, the ribbon `menuTitle`: hence `title: Multiple Response Frequencies` + `menuTitle: Frequencies`
  for `mrfrequencies` (same for `mrcrosstabs`), in the `.a.yaml`, which overrides `0000.yaml` when compiling.
- **Panel:** follows the selected analysis (target button); opened from the list, a page has a "Run ..." button.
  The search only looks at titles, not at the pages' text.
- **Content:** the first `#` heading becomes the panel's title. Headings to `####`, lists, tables, code, bold, quotes,
  KaTeX maths (`$...$`, `$$...$$`: a literal `$` may need `\$`). **No images** (tag removed, and the server only
  serves `.md`), no HTML styling. External links open in the browser; `#anchor` links do nothing, nor can a
  page link to another module's.
- **Prefer lists to tables:** the panel is narrow (about 320 px), and a long text column squeezes the first one,
  cut in mid-word ("Grou/ped").
- **One language only:** no per-language version, jmv's pages are in English whatever the interface.
- **jmv's outline**, to follow: Overview, When to use it, (Assumptions), Options, Results, Example (bundled data set),
  References; 4-10 KB a page.
- **References, as in jmv's pages (2026-12-20):** the theory first, then the sentence naming the packages used, then
  their references (an article presenting a package, as for `qqplotr`/`qqconf`, goes there). APA, en dash in page
  ranges, no DOI/URL. ggplot2 is cited by Wickham's book (2016), not by the package as jmv does.
- **vijPlots' pages (2026-12-19):** `index.md`, the 15 visible analyses, and `topics/appearance.md` (facets, axes,
  legend, titles, palettes: described once, linked from every page). Not written for the legacy analyses. An
  option renamed, added or changed means updating its page, and figures in the "Example" sections come from
  real outputs on the bundled data sets: recompute them if those change.
- **`vijHelpMessage()` texts: hidden on jamovi 29+, to be removed later (user's decision, 2026-12-19).** Shown in the
  results while no variable is selected, by `likertplot`, `qqplot`, `mrfrequencies`, `mrcrosstabs` (and the 3 legacy
  analyses, which have no page). The pages cover all of them, and the user expects jamovi's developers to want these
  per-module messages gone. `vijHelpMessage()` returns at once when `packageVersion("jmv") >= "29"`: jamovi doesn't
  give modules its version, jmvcore is 28.3 in both 28 and 29, but jmv is 29.0 in jamovi 29 and 2.8.0 before
  (`FALSE` in the local R, without jmv). Checked in jamovi 29's interface for the 4 visible ones. As long as jamovi
  2.7/28 are supported, an option changed in one of these analyses means updating **both** the message (and `fr.po`)
  and the page. **Rule (user, 2026-12-22):** correct what becomes wrong in the messages, but don't enrich them: new
  explanations go to the pages only. A message is a single `msgid`: change `fr.po` and `catalog.pot` with the code, or
  it goes back to English. Then remove the 4 visible ones altogether: `.showHelpMessage()`, its call in `.init()`, the `fr.po`
  strings. `utils.R` being shared, **vijMulti loses its messages on jamovi 29 too: write its help pages (PCA, CA,
  MCA) before its next release.**
- **Trying without touching the installed jamovi:** its server runs alone, in a browser: from `Contents/MacOS`, export
  `Resources/env.conf`'s variables and a temporary `HOME` **and** `CFFIXED_USER_HOME` (without the latter, the R engine
  silently runs the user's installed modules, only the interface and help coming from the copy), unzip the `.jmo` into
  `$HOME/Library/Application Support/jamovi/modules/`, run `./python -u -m jamovi.server 41555`, and open the URL
  with `access_key` it prints.

### Shared utilities (`R/utils.R`, `R/utilsPlots.R`)

`R/utils.R` and `tests/testthat/test-utils.R` are **identical in vijPlots and vijMulti** (split
2026-11-22): edit them here, then copy them to `../vijMulti/` and check with the two
`identical(readLines(...))` lines of `build.R`. They hold the generic presentation helpers, some
unused by vijMulti (`vijVar()`, `vijOneColorOfPalette()`, `vijFormatCount()`, `lastColor` of
`vijColorScale()`). Helpers tied to vijPlots' own features go to `R/utilsPlots.R` (tests in
`test-utilsPlots.R`): `vijGridLines()`, `vijHideAxis()`, `vijNudgePosition()`. A new helper goes to
`utils.R` if it is generic, to `utilsPlots.R` if it depends on vijPlots-only options or plots.

All prefixed `vij*` for easy grepping: `vijColorScale()`/`vijColorPalette()`/`vijColorPaletteNlevels()`
build palette scales from the `colorPalette` option; `vijTitlesAndLabels()`/`vijTitleAndLabelFormat()`
build `labs()` and axis/legend theme from the title/subtitle/caption/axis options every module
exposes; `vijHelpMessage()`/`vijErrorMessage()`/`vijWarningMessage()`/`vijDebugMessage()` write to
`self$results$todo`; `vijDebugPlot(self, plot)` — called at the end of every `.plot()` — forces an
eager build to surface any ggplot2 warning/message as a Notice instead of letting jmvcore silently
swallow it (see gotcha below). `vijNudgePosition(position, x)` returns a ggplot2 position (e.g.
`position_jitter()`, `position_dodge()`) followed by a horizontal nudge `x` (see "Module size").

### Data helpers (`R/utilsData.R`)

Data preparation/tabulation shared by several analyses (unlike `utils.R`, which is
presentation-only and shared with vijMulti): `vijFrequencyTable(self, plotData, inner, outer,
facet, nMissing)` fills the optional frequency table (`self$results$frequencies`) of
`barplot`/`piechart` from the aggregated plot data. It takes `self` because jmvcore's `.()`
translation function looks `self` up in its caller. When weighted counts are decimal, it switches
the `counts` column (declared `integer` in the `.r.yaml`, which would round them) to `number` by
setting the column's private `.type` field (`table$columns[['counts']]$.__enclos_env__$private$.type`):
this is deliberate, the approach of `jmv::descriptives` for its frequency tables, as jmvcore has no
setter for a column type — not a mistake to "fix" (vijMulti's CA builds its columns in `.run()`
instead, with the type chosen at creation). `vijWeightedData(self, varNames, countsName, ignoreNA)` builds the
weighted data of `barplot`/`piechart`/`mosaic` (`.COUNTS` from the `countsName` variable, else jamovi's
weights, else 1; missing/negative/infinite weights rejected on every row, as in
`jmv::conttables`; missing values left out when `ignoreNA`, counted in `nMissing`; zero-weight
rows dropped) and returns `list(data, nMissing)`, or `NULL` when no row is left;
`vijWeightsMessage(self, countsName)` shows the "data is weighted" notice from `.init()`.
`vijOneHotEncoding(aCol, separator, na, init)` turns the multi-valued variable of `mrfrequencies`/
`mrcrosstabs` ("onevar" mode, e.g. `"a;b"`) into one 0/1 column per distinct response, one row per
case (a missing or separator-only value gives an `NA` row when `na`), or returns just the distinct
responses when `init` (for the tables' `.init()`); it takes no `self`. It fills the data.frame column
by column on purpose: the former nested `vapply()` came out as a plain vector, not a one-row matrix,
when the data had a single row (fixed 2026-10-24). `vijLumpLevels(f, w, method, prop, otherLevel)`
lumps the small categories of `piechart`/`barplot` (see "combining small categories" below) and returns the
factor, or `NULL` when nothing is lumped; it takes no `self` (`otherLevel` is translated by the caller).
`vijDropMissing(data, names)` leaves out the rows with a missing value in one of the columns `names` (`NULL`
names skipped: data unchanged), keeping row names and custom column attributes (see the gotcha on
row-subsetting below); used by `boxplot`, `barchart`, `raincloud`, `linechart`, `areachart`, `scatterplot`.
Written as successive calls (values, then groups under `if (ignoreNA)`), never with an `if` inside the
arguments (user's preference, 2026-11-24). Missing *numeric* values are left out in `.run()`, not by
ggplot2 (whose "Removed rows" warnings `vijDebugPlot()` shows): `naOmit()` in `histogram`/`qqplot`/
`lollipop`, `vijDropMissing()` in `barchart`/`scatterplot`/`raincloud`/`areachart`
(one variable; several: `values_drop_na` when pivoting in `.plot()`, the row may hold other values).
Exceptions: `boxplot` keeps them (several variables per row; `na.rm = TRUE` layers), `linechart` too (a
gap in the line). Since 2026-11-24, `raincloud`'s jittered points move sideways when the variable has
missing values (the seeded jitter no longer draws for the NA rows); areas unchanged.
`vijToNumeric(x)` = `jmvcore::toNumeric()` with `±Inf` turned into `NA`, used for every numeric variable
of the 9 analyses above (2026-11-24), so infinite values follow the missing-value handling: same plots
as with `NA` (checked on 10 cases). jamovi can produce them (a computed `BOXCOX(A, -1)` gives `-Inf` where
`A = 0`; division by zero, `LN(0)`, `EXP(1000)` give a missing value), and before, `histogram` drew no bins
(binwidth from `range()`), `qqplot` failed, `lollipop`'s mean was `-Inf`, `linechart` plunged to the
panel's edge. `na.rm = TRUE` is no substitute: geoms with no stat keep `±Inf` (drawn at the edge), and our
own `mean()`/`sd()`/`range()` give `±Inf`/`NaN`. jmvcore's `rejectInf` (default TRUE for `Variables`, FALSE
for `Variable`) never fires in jamovi: `Analysis$init()` checks the data then, but jamovi only gives it the
header (empty columns), and `.run()` reads the rows unchecked; it fires only on an R call with `data =`
(so tests can't put `±Inf` in `boxplot`/`linechart` `vars`). Weights keep their own error on infinite values. Options
are passed explicitly (user's preference), `self` is only used for `self$data`, errors and `.()`.

### Non-obvious runtime gotchas

- Keep validation and expensive/one-off computation (parameter estimation, model fitting, data
  compatibility checks) in `.run()`, not `.plot()`. `.run()` executes once per actual analysis run
  and its result is cached via `image$setState(...)`, but `.plot()` can be invoked multiple times
  per run (resizing, re-render) — anything placed there re-executes on every call. `qqplot.b.R` was
  refactored (2026-08-22) to move its distribution-compatibility checks and MLE/MME parameter
  estimation from `.plot()` into `.run()`, storing the computed `params` alongside `data` in the
  state list (`image$setState(list(data = data, params = params))`) so `.plot()` just reads them
  back — the pattern to follow for any analysis that fits/estimates something before plotting.
  `boxplot.b.R` was similarly refactored (2026-08-25) to move its outlier detection (the
  `private$.isOutlier()` loop building the `.outliers_<var>` columns, needed only when a `label`
  variable is set) from `.plot()` into `.run()`, appending those columns to `data` before
  `image$setState(data)` so `.plot()` just reads them back from `plotData` — same rationale as
  `qqplot.b.R`, plus it means every `.plot()` re-render no longer redoes the outlier pass.
- What goes into `image$setState()` is saved into the user's `.omv`, once per analysis, as
  jamovi's docs say (tuts0301-image-state-performance). Checked 2026-11-08 by decoding the committed
  `data/vijPlots.omv` (protobuf `state` field of each results element, gzip-`memCompress`ed RDS): 18
  states, e.g. `barplot` 6 rows, `piechart` 10, `barchart` 10 and 5, `lollipop` 5, `mosaic` 10, vs
  148 rows for `histogram`. A file can also hold none: on jamovi 28.17, an analysis loaded from a
  file loses its state and gets one again only once it is re-run in the session. Seen 2026-11-08:
  the demo saved at 09:10 had 18 states; reopened, given the decimal point (plots redrawn) and
  saved at 09:21, it had 0; a copy where the user re-ran the first 3 analyses had exactly those 3.
  jamovi 28.17's server drops any state read from a file (`Analysis.drop_state()`, a
  security measure: R would restore arbitrary code), so on jamovi 28 a reopened analysis re-runs
  `.run()` before anything needs the state; jamovi 2.7.41's server has no such step. Don't
  conclude "no state in the file" from small `analysis` entries: compressed states are small
  (a few hundred bytes for the summary plots). The summary-shaped plots (`barchart`, `barplot`, `piechart`, `lollipop`) therefore aggregate in
  `.run()` and store one row per bar/slice/lollipop, not one row per case (`lollipop`'s "Values"
  mode excepted: it draws each value). The plots that genuinely need the raw rows (`histogram`,
  `scatterplot`, `boxplot`, `raincloud`, `qqplot`) deliberately keep the selected columns in the
  state: this is the same approach as jamovi's own jmvPlots module (its `jmvhist.b.R`, `scat.b.R`
  and `jmvbox.b.R` all `image$setState(df)` the selected rows in `.run()`, with no `requiresData`
  on the Image — checked 2026-10-13). An audit suggesting to switch them to `requiresData: true`
  + reading `self$data` in `.plot()` is a file-size vs redraw-time trade-off already decided, not
  a defect — don't "fix" it.
- **jamovi drops results messages above 4 MiB** (found 2026-12-17): its server's nanomsg socket has
  `RCVMAXSIZE = 4 * 1024 * 1024` (`server/jamovi/server/engine.py`, jamovi 28 and 2.7.41), and the results
  message carries the compressed state (`memCompress(saveRDS(state))`, jmvcore only *prints* a warning
  above 500 KB). A larger message is silently dropped: the analysis stays "running" forever, no error.
  Seen with `qqplot` at 300,000 rows: 3.5 MB state without band (shown in 2-3 s), 8.8 MB with a Pointwise
  band (never shown); R side run + render take 3.5 s with jamovi's own R. Full-precision doubles don't
  compress (about 500,000 of them fill 4 MiB), data with few decimals do: at 300,000 rows, `histogram` 2.1
  -> 0.7 MB, `scatterplot` 4.7 -> 1.7 MB (full precision -> 2 decimals), but `qqplot` with a band 8.5 -> 6.8
  MB, as its theoretical quantiles and band are computed doubles. The user's tests at 300,000 rows
  (`barplot`, `histogram`, `scatterplot`, `barchart` with points, `raincloud`) all displayed in 1-2 s:
  `qqplot` hits the limit first; the raw-row analyses only with large full-precision variables.
  **Fixed in `qqplot` (2026-12-17, 1.5.1):** above 10,000 observations in all (snapshots and smaller
  documents unchanged), `.qqData()` calls `private$.roundToRange()`, which rounds the points' and band's
  `x`/`y`/`lower`/`upper` to 1/10,000 of each column's range (`r[1] + round((x - r[1]) / step) * step` on
  finite values, KS's `±Inf` kept; `signif()` would wreck a narrow range like 12340-12350): every row kept,
  shift <= 1/20,000 of the range, rendering unchanged. **Changed 2026-12-22:** rounded within each group, with
  the step `min(range / 10,000, IQR / 250)`: with an extreme value (0-100 plus 1e7) or groups of very different scales, the
  other values collapsed onto a few levels, visible with a manual axis range or free scales. 250 and not 500 or 1000:
  1,000,000 Cauchy values, 3 groups, detrended give 2.67 MB (3.44 and 4.39 otherwise); normal values unchanged (0.29 MB
  at 300,000, 0.50 detrended). The threshold is still on all the observations, so above it a group may differ from its
  plot alone (rounded or not).
  Along with it, the per-group `rbind()` uses `unname()`: a named list gave character row names (`a.1`...),
  0.9 MB at 300,000 rows. Measured: 300,000 rows 6.1-6.5 -> 0.23-0.28 MB (Pointwise, KS, detrended ELL), 2
  groups 7.9 -> 0.41 MB, 1,000,000 rows and 3 groups 21.6 -> 0.71 MB. Rejected: thinning points and band to
  one row per cell of a 2000-cell grid (8.8 -> 0.15 MB, but gaps if zoomed).
  Dropping the bands above a threshold instead was considered: not a substitute (without band the state is
  still 3.5 MB at 300,000), and the user found the bands still visible in the tails at 100,000 (qqplotr,
  detrended plot, 2026-12-17), so they keep a meaning at that size.
- **`scatterplot`'s "Smooth" line (`lineMethod: loess`) doesn't scale** (found 2026-12-17, user's test at
  300,000 rows: no plot). Not the state: `geom_smooth(method = "loess")` runs in `.plot()`, on every render.
  `loess.control(trace.hat = "exact")`, R's default, is O(n²) (se = FALSE: 16 s at 50,000 rows); with
  `"approximate"` (R's docs recommend it above about 1000 points) the fit is identical (diff 0) and takes
  0.3 s at 300,000. The confidence interval (`lineSE`, TRUE by default) stays O(n²) (6.9 s at 30,000) and
  fails above about 40,000 rows ("workspace required ... too large", ggplot2 then drops the whole layer
  with a warning). ggplot2's own `method = "auto"` switches to `mgcv::gam()` above 1000 rows for that reason.
  **Fixed (2026-12-17, 1.5.1):** counted per fitted line (`private$.largestFit()`: largest group × facet
  cell, `useNA = "ifany"`), `method.args = list(control = stats::loess.control(trace.hat = "approximate"))`
  above 1000 points (`list()` below: snapshots unchanged; the interval moves by about 1e-5), and no interval
  above 10,000 points (0.8 s per render there with the approximate trace), with a warning from `.run()`
  rather than an error (user's decision: an error would drop the whole scatterplot for an interval as thin
  as the line at that size). `lm` and its interval are instant at 300,000 rows: no limit.
  **Switching to `mgcv::gam()` above a threshold, as ggplot2's `method = NULL` does, rejected (user's
  decision, 2026-12-17):** a different curve (loess's span 0.75 flattens what gam follows: up to 0.7 noise
  SD apart on a sine, 2.2 mpg on `mpg` × 50), so the shape would jump at the threshold and change existing
  documents; 3.7 s per render at 300,000 (with interval); fails on a group with < 10 distinct x ("insufficient
  unique values to support 10 knots"). mgcv ships with jamovi's R (28 and 2.7.41). A user-chosen "GAM"
  method was mentioned, not done.
- **Keep the `jmvcore::select()` at the start of `.run()`** (checked 2026-11-28, jmvcore 28.3). In
  jamovi, `self$data` holds only `self$options$varsRequired`: the variables of *every*
  Variable/Variables option, including those of an inactive mode. So the `select()` does nothing
  there, except in `areachart` (drops the other mode's variables from the state) and the legacy
  `corresp` (its `naOmit()` would drop rows over the other mode's variables). In an R call (tests),
  `self$data` is the whole data.frame. Without the `select()`, 7 states would hold every column:
  `histogram`, `boxplot`, `raincloud`, `scatterplot`, `linechart`, `areachart`, `likertplot`. And the
  `naOmit()`/`complete.cases()` that follows would drop rows over unused columns in 6 analyses:
  `histogram`, `lollipop`, `qqplot`, and `vijWeightedData()`'s `barplot`/`piechart`/`mosaic`. Only
  `barchart`'s (and the legacy `principal`'s) is superfluous: kept anyway (user's decision), same
  pattern as the others and a safeguard if a `naOmit()` or raw rows ever reach its state.
- Row-subsetting a data.frame with base `[` (`df <- df[keep, ]`, e.g. to drop `NA`-group rows)
  silently drops each column's *custom* attributes — `levels`/`class` on a factor survive, but an
  attribute like the `"values"` numeric-coding attribute jmvcore attaches to labelled factor
  columns does not (confirmed this isn't data.frame-specific: plain vector subsetting, `f[keep]`,
  drops it too). `jmvcore::toNumeric()` reads that `"values"` attribute to convert such a factor to
  its underlying numeric codes, silently falling back to returning the (non-numeric) factor
  unchanged when it's missing — which then surfaces downstream as a confusing
  `stats::median()`/`wilcox.test()` error ("need numeric data" / "'x' must be numeric"), not an
  error at the subsetting line itself. Bit `likertplot.b.R`'s `ignoreNA` handling (2026-08-23) when
  its NA-row filter was moved from `.plot()` into `.run()`, ahead of the Mann-Whitney/Kruskal-Wallis/
  pairwise tests that call `toNumeric()` on the filtered columns — fixed by switching to
  `dplyr::filter()`. But `dplyr::filter()` has the opposite trap (checked 2026-11-24, dplyr 1.2.1):
  it keeps custom column attributes, yet replaces *integer* row names by `1..n` (character ones
  survive). Row names are jamovi's spreadsheet row numbers: `jmvcore::select()` keeps them, and jmv
  uses them (`descriptives`' extreme values, `setRowNums()` of output variables), so a future
  "row number" label would be wrong after `dplyr::filter()`. To drop missing values on some columns,
  use `vijDropMissing()` (`utilsData.R`): base `[` (keeps row names) then each column's attributes
  restored, exactly what `jmvcore::naOmit()` does on all columns (a test checks they're identical).
  `naOmit()` also adds `na.action`/`nRowsOmitted` to the data.frame: read by nothing in jmv/jmvcore/
  vijPlots, so `vijDropMissing()` doesn't (user's decision, 2026-11-24).
- The generated `<name>(...)` wrapper's `for (v in group) ...` / `for (v in facet) ...` lines are
  **not** guarded by `missing()`. Calling it with `data=` supplied directly (as tests do) and
  omitting `group`/`facet` throws `"argument is missing, with no default"`. Always pass them
  explicitly (even `NULL`) in that calling style.
- `jmvcore::select(df, character(0))` errors on the currently installed `jmvcore`, reproducible
  standalone outside vijPlots entirely. This means any analysis run with zero required variables
  selected crashes inside the base `Analysis$init()`, *before* the module's own
  `if (is.null(self$options$<var>)) return(FALSE)` guard in `.run()` is ever reached. Don't write
  "no variable selected" tests that go through a full `analysis$run()`/wrapper call.
- A separate, unrelated gotcha bites when a `.a.yaml` option has no `default:` key:
  `jmvtools::prepare()` then generates that argument with **no default value** in the wrapper
  function signature (not just missing a `missing()` guard). Omitting it in a direct `data=` call
  throws `"argument \"<name>\" is missing, with no default"` as soon as the wrapper builds
  `<name>Options$new(...)`. This bit `piechart`'s `labType`, `multcorresp`'s
  `discrimSubtitleText`/`discrimCaptionText`, `principal`'s `screeSubtitleText`, and the `mode`
  option in `areachart`/`corresp`/`mrcrosstabs`/`mrfrequencies` — all now fixed with an explicit
  `default:`, and as of 2026-08-10 a full scan of every `jamovi/*.a.yaml` found no more `List`/
  `Bool`/`Number`/`Integer`/`String` option missing one. Still worth checking a new/edited
  analysis's generated `<name>.h.R` signature for arguments without a default before writing its
  test file (and passing those explicitly), since nothing prevents a future option from
  reintroducing this.
- `jmvcore::Analysis$.render()` always wraps the real plot print in
  `suppressWarnings(suppressMessages(print(result)))` — any ggplot2 warning/message raised while
  rendering through the normal jamovi/testthat pipeline is silently swallowed, including the
  `cli_inform()`-based "Ignoring unknown labels"/"Scale ... already present" diagnostics (these are
  `message`-class conditions, not `warning`-class, despite reading like warnings — a `warning=`
  handler alone won't catch them). `vijDebugPlot(self, plot)` forces an eager
  `ggplot2::ggplot_build()` to catch and surface them as Notices in the results pane instead — but
  only when `DESCRIPTION`'s `Version` has a 4th component (e.g. `1.3.0.0`); it's a no-op on the
  plain `x.y.z` release version. Bump to a 4-part version locally to see these during testing, and
  use a 3-part version before publishing. `jamovi/0000.yaml`'s own `version:` field is a separate
  number and must always stay strict 3-part (jamovi module registry requirement) — never give it a
  4th component.
- `self$options[['decSymbol']]` (read by 7 analyses for `scales::label_percent(decimal.mark = ...)`)
  is **not** a module option and must not be added to any `.a.yaml`: it is an active binding of
  `jmvcore::Options`, like `theme`/`palette`/`ppi`, fed by jamovi's global decimal-symbol
  preference. It defaults to `"."` and is never `NULL` (checked on jmvcore 2.7.38) — reviewers
  keep flagging it as an undefined option, it is not. Its one real limitation is jmvcore-side, on
  jamovi 2.7 only (since then, jmvcore 28.3's `compProtoBuf()` reports `decSymbol`: read in jamovi 28.21 and 29's
  code on 2026-12-19, not tried in the interface): `Options$compProtoBuf()` only tracks `theme`, `palette` and declared options, so a change of
  decimal symbol is never reported as an option change — an already-rendered plot is not redrawn
  until another option changes, and listing `decSymbol` in a `clearWith:` has no effect (tried on
  `mrfrequencies`/`mrcrosstabs`, 2026-10-13).
  Keep passing `decimal.mark = self$options[['decSymbol']]` explicitly to the label formats
  (`scales::label_percent()`/`label_number()`, `vijFormatCount()`), even though it looks
  redundant: while rendering a plot, `jmvcore::Analysis$.createImage()` sets R's `OutDec` to the
  decimal symbol, but only jmvcore 28.x (jamovi 28) also sets `scales.decimal.mark`, which
  `scales` functions read when `decimal.mark` is `NULL`; jmvcore 2.7.35 (jamovi 2.7.37, "solid")
  sets `OutDec` only (checked 2026-10-23). So on jamovi 2.7.x, `scales` labels without an explicit
  `decimal.mark` would show a `.` — whereas numbers converted by `as.character()`/`format()`/
  `formatC()` at render time (e.g. `barchart`'s `round()` labels) follow `OutDec` on both versions.
  Neither applies to text formatted in `.run()` (outside rendering). **Keep them even without
  2.7.x** (tried 2026-12-19): only the `scales` formats could do without (with the option set, same labels),
  `vijFormatCount()` uses `formatC()`, which needs the symbol, and is also called in `.run()`; two styles for no gain.
- `vijTitlesAndLabels()` takes an optional `plot` argument: when supplied, it inspects
  `plot$mapping`/`layer$mapping` (minus each layer's `aes_params`, which shadow an inherited
  mapping — e.g. `geom_histogram(fill = fixedColor)`) to decide which of `fill`/`colour`/`shape`
  are actually used, so it only sets a `labs()` legend title for aesthetics really present in the
  plot. Skipping this (or passing no `plot`) risks ggplot2's "Ignoring unknown labels" diagnostic.
  Don't use `ggplot2::get_labs()` for this check — it calls a full `ggplot2::ggplot_build()`
  internally (~300x slower in informal benchmarking), doubling the real render cost on every plot.
- Default titles given to `vijTitlesAndLabels()` may be symbols: most `.plot()` functions build
  `defaults <- list(x = ..., y = ..., legend = ...)` from the same `rlang::sym()`/`vijVar()` objects
  they use in `aes()`. `vijTitlesAndLabels()` converts any symbol default to a string on entry
  (fixed 2026-10-10) — keep that conversion, and never pass a symbol straight to `ggplot2::labs()`
  elsewhere: ggplot2 renders a symbol label as a plotmath expression, not as plain text. Two
  consequences were confirmed before the fix: a variable named after a plotmath keyword was
  displayed as the Greek letter (`alpha`, `beta`, `Delta` -> α, β, Δ in axis/legend titles), and
  an expression title is taller than the same text (legend title "Group": 18.35 pt vs 15.86 pt),
  which is why the fix moved 94 visual snapshots by about a pixel (same text, same elements, same
  colours — only positions, and svglite writing one `<text>` per title instead of one per
  character).
- **Index columns with a string, never with a symbol** (done 2026-11-24): `plotData[[self$options$x]]`,
  or a `xName` string kept next to its `x` symbol when the name depends on a branch or is used often
  (`areachart`'s `timeVarName`, `mosaic`'s `categoryName`/`groupName`). `plotData[[sym]]` works (`[[`
  accepts a symbol on a data.frame, a tibble and a list; only `df[sym]` errors), but reviewers kept
  flagging it as an error. The 18 occurrences of `.plot()` (areachart, linechart, boxplot, histogram,
  mosaic, scatterplot; barplot had none left) were replaced with no snapshot change; the lines no test
  ran (`boxplot`'s group sorting, `mosaic`'s facets with "Category %") gave identical SVGs by hand.
- When forcing legend order via `guides(aes = guide_legend(order = N))` on a plot with multiple
  legends, set an explicit `order` on *every* merged aesthetic (e.g. `color`/`fill`/`shape` all
  mapped to the same grouping variable), not just the one you care about positioning — an
  aesthetic left at the default `order = 0` sorts by an internal hash rather than code order, so
  its position relative to an explicitly-ordered one is not deterministic across different
  grouping variables/data (seen in `scatterplot.b.R`'s size-vs-group legend ordering).
- `Table$setNote(key, NULL)` (or `""`) does **not** reliably clear a previously-shown note on the
  jamovi client (confirmed live on jamovi 28.2/jmvcore 2.7.38) unless the table's `rows:` in its
  `.r.yaml` is a non-zero value — a `rows: 0` (fully dynamic) table keeps showing a stale note from
  the last successful run even though its rows/columns correctly reset to empty.
  **Update (2026-10-17): no longer reproduced on jamovi 28.13/jmvcore 28.3** — after a
  `reject()`-interrupted run (weights with a negative value), `barplot`/`piechart`'s `rows: 0`
  frequency table was emptied and its `'missing'` note cleared. The exact fixing version is
  unknown. The `corresp` `rows: 1` + `deleteRows()` workaround is left as is (legacy analysis, see
  Overview). This was root-caused
  and fixed for `corresp`'s `eigenvalues`/`chisq` note (`rows: 1` + an explicit `deleteRows()` before
  repopulating, to work around the phantom placeholder row `rows: 1` itself introduces — see
  `corresp.b.R`'s `.run()`). Note this is specifically a `reject()`-interrupted-run problem, not a
  general one: an `if (...) setNote(key, text)` with no `else setNote(key, NULL)` branch is safe on a
  normal *successful* run — confirmed live that toggling an option so the guard turns false (e.g.
  `principal`'s rotation option going from `Varimax` back to `none`) correctly clears the note,
  presumably via `clearWith` doing its usual client-side job when the run actually completes. The
  failure mode only shows up when that same option change *also* causes an unrelated validation
  `reject()` before `.run()` reaches the `setNote()` line — then the note is left showing the stale
  pre-change text, same as the `chisq` case. `principal.b.R`'s unguarded notes (`summaryTable`/
  `loadingTable`/`obsTable`'s `'rot'`, `loadingTable`/`obsTable`'s `'norm'`, `obsTable`'s `"100"`) are
  left unfixed for now on that basis — the overlap needed to actually trigger it is narrow, and
  fixing it would need the same `rows: N` + `deleteRows()` treatment as `chisq`, which isn't
  worthwhile pre-emptively without a concrete repro. More fundamentally, `rows: N` + `deleteRows()`
  is a per-table workaround for what is really a jmvcore/jamovi-side bug (`setNote(key, NULL)` not
  reliably clearing a `rows: 0` table's note) — it was applied to `corresp` because that one had a
  concrete repro, not adopted as the standard pattern to sprinkle across every `rows: 0` table with
  an unguarded note. The proper fix belongs upstream in jmvcore/jamovi, not module-by-module here.
  `multcorresp.b.R` has the same unfixed pattern, on `eigenvalues`'s `'method'`/`'adjusted'` notes,
  `discrim`'s `'sup'` note, `categories`'s `'normalization'`/`'sup'` notes, and `observations`'s
  `"100"`/`'normalization'` notes — all set after `.run()`'s early reject points (no data, MCA
  failed, `dimNum > res$nd.max`), all on `rows: 0` tables. Same call: not worth fixing pre-emptively.
- Never build a formula by pasting/`reformulate()`-ing a raw jamovi variable name into text: any
  name containing a space or other non-syntactic character (`!`, `+`, `?`, `%`, `-`, and even a
  literal backtick) breaks `stats::reformulate()`/`as.formula()` at parse time, since neither
  backtick-quotes automatically. This crashed `mosaic.b.R`'s `.mosaicData()` (fixed 2026-08-31):
  `stats::xtabs(stats::reformulate(c(categoryName, groupName), response = "freq"), data = subDf)`
  raised a raw, uncaught `str2lang()` parse error whenever the category/group variable name had a
  space. Fixed by building the formula with `jmvcore::composeFormula(lhs, rhs)` instead (it
  backtick-escapes each component correctly, including a literal backtick in the name) — the same
  pattern already used in `corresp.b.R` (`jmvcore::composeFormula('.COUNTS', c(rowVarName,
  colVarName))`) — so prefer that over ad hoc `rlang::expr(lhs ~ !!sym1 + !!sym2)`-style
  workarounds when a formula needs to be built from raw jamovi variable names. Swept all 18
  analyses afterward with a battery of ad hoc (non-testthat) scripts using variable names with
  spaces/`!+?%-`/backticks and with non-ASCII characters (accented Latin, Chinese, Japanese) — all
  passed, so this was an isolated case, not a systemic issue.
- **Name conflicts with the user's variables** (audit of 2026-11-24). Two kinds, both reproduced and fixed:
  an internal column named like a user variable (qqplot stored the group under the variable's own name,
  so a group `x`/`y`/`lower`/`upper` overwrote its point/band columns: now `.GROUP`), and a bare R local
  inside a data-masking call (`mutate()`/`filter()`/`summarise()`, or `aes()` outside `after_stat()`),
  shadowed by a column of the same name: boxplot's `private`/`whiskerCoef`, mosaic's `self`, likertplot's
  `ques`/`group` (answer levels become columns), `vijFrequencyTable()`'s `facetLevel`/`outerLevel`. Inject
  locals with `!!` (or compute outside the mask); internal columns get a dotted upper-case name. Safe as
  is: the index of `.data[[x]]`, `pick(all_of(x))`, function calls (R skips non-function bindings) and
  `after_stat()` (computed data). Each case has a test renaming a variable to the conflicting name.
  A dotted internal name that *does* conflict with a selected variable (`.COUNTS`, `.X`, `.variable`/`.value`,
  histogram's `.value`/`.label` with a mean/median line...) is rejected in `.run()` by
  `vijCheckReservedNames(self, varNames, reserved)` (`utilsData.R`, used by 8 analyses): an error, not a
  warning (the plot would be wrong), and only for the names that really conflict, not every name starting
  with a dot (user's decision, 2026-11-24: e.g. qqplot's `.GROUP` works as a variable name, rejecting it
  would break documents for nothing).
- Missing values kept as a category ("Ignore missing values/groups" unchecked) are labelled
  `"(Missing)"` (translated, fr "(Manquant)"), not ggplot2's default `"NA"` (changed 2026-10-21, in
  all 9 analyses that can keep them: `barplot`, `piechart`, `mosaic`, `boxplot`, `barchart`,
  `raincloud`, `linechart`, `areachart`, `scatterplot`, plus `likertplot`). `vijLabelNA(self)`
  (`utils.R`) returns the labelling function; each `.plot()` creates it once (`labelNA <-
  vijLabelNA(self)`) and passes it to every place a level is shown: `vijColorScale(..., labels =
  labelNA)` (new `labels` argument, default `waiver()`), `scale_x_discrete(labels = )`, other
  discrete scales (`scale_shape_manual`, `scale_linetype_discrete`), `facet_wrap(labeller =
  ggplot2::as_labeller(labelNA))`, hand-built axes (`mosaic`) and text labels (`piechart`'s
  "Group" labels); `vijFrequencyTable()` uses it too. The real `NA` stays in the data: a text level
  would lose the gray `na.value`, and anything converted in `.run()` is saved in the `.omv` in the
  language of the moment. When an aesthetic is mapped to the group on several merged scales
  (`raincloud`: fill/colour/slab_color; `scatterplot`: colour/fill/shape), give all of them the
  same `labels`, or the legend splits. Exception: `likertplot` turns a missing *group* into a real
  text level in `.run()` (it is a group of its own in the frequency table and the comparison
  tests), now `vijLabelNA(self)(NA)` instead of `"NA"` — so its label is saved in the `.omv` in the
  run's language (accepted: harmless, the group never drives the colour). Fixed along the way:
  `linechart` with several variables drew no line at all for a missing group (ggplot2's NA
  linetype is blank): now `na.value = "dotted"`, and `addNA()` in its `interaction()` grouping so
  the variables' NA lines aren't merged into one. "(Missing)" is translated in `fr.po` ("(Manquant)").
- Percent labels and axes use a **thin space** (U+2009) before `%`, not a regular space:
  `scales::label_percent(suffix = "\u2009%", ...)` — the source files hold the character itself — in every analysis
  that formats percentages (`areachart`, `barplot`, `mosaic`, `piechart`, `mrfrequencies`,
  `mrcrosstabs`, plus the legacy ones). It looks like a plain space in an editor: keep the same
  character when writing or moving such code (a find-and-replace on `' %'` with a regular space
  won't match), and normalize it in tests that compare label text
  (`gsub("\u2009", " ", label)`, as in `test-piechart.R`).
- A plot Image with an explicit `clearWith:` list in its `.r.yaml` (currently `mrfrequencies`,
  `mrcrosstabs`, `likertplot`, and the legacy `principal`, `corresp`, `multcorresp`; `qqplot` and
  `piechart`'s lists are on their tables only) is redrawn only when one of the listed options changes. When adding an option
  that affects such a plot, add it to that list too, or toggling it in jamovi leaves the plot
  unchanged. Tests don't catch this: they render once with the option already set, so the snapshot
  looks right (bit the `xGridLines`/`yGridLines` options, 2026-10-20). Images without `clearWith:`
  (all the other analyses) are redrawn on any option change.
- In a `.u.yaml` `enable:`, a Variable option (`columns`, `facet`, `group`...) can't be tested
  positively: `(columns)` or `columns && x` doesn't work (jamovi bug, all analyses). Write
  `!(!columns)`; the negative `!columns` works.
- `barchart`'s observations (`showPoints`, added 2026-10-28) draw the raw values over the bars.
  `.run()` keeps them in the state (`points`: `.X`, group, facet, `.PY`) only when `.showPoints()`
  allows it (mean or median, not stacked with a group); the points layer comes right after
  `geom_col`, under the labels and the error bars. Both `barType`s use
  `private$.positionJitterDodge(single)`, a ggproto `Position` that works out each bar's slot from the
  bars themselves, not from the points ("dodge2": 0.9 / largest number of bars at any x, bars centred;
  "dodge": 0.9 / number of bars at this x), and jitters each bar's points with a seed of its own.
  **Don't use `ggplot2::PositionDodge2`/`position_dodge2()`, nor `ggpp::position_dodge2nudge()` (which
  extends it), for points:** they treat every point as an element to dodge, so with unequal counts
  per bar the slots shrink and the points spread over the whole category. The first version did
  exactly that and passed its tests, which had the same number of points in every bar: the tests now
  use very unequal counts (`penguins`, `ignoreNA = FALSE`), keep it so. **Nor
  `ggplot2::position_jitterdodge()`:** before ggplot2 4.0.0 (its NEWS: "now dodges by `group`") it
  needs a fill/colour aesthetic to dodge by and fails with only `group` ("requires at least one
  aesthetic to dodge by", reproduced on 3.5.2); `minApp: 2.7.1` in `jamovi/0000.yaml` means jamovi 2.7
  users run ggplot2 3.5. It was used in the first versions, and doesn't follow the bars in an incomplete
  category either. The position was tested on ggplot2 3.5.2 in isolation, not the whole module (the
  other installed packages don't load with it); a test checks the layer's position class.
- Random draws in `barchart` (bootstrap CI, jitter) use `withr::with_seed(strtoi(substr(rlang::hash(x),
  1, 7), 16L), ...)` rather than `set.seed()`: same values, and the global RNG is left alone.
  `withr` is in `Imports` for that (it was already installed through ggplot2).
  These seeds depend on the installed `rlang`: 1.3.0 changed every `rlang::hash()` value (its NEWS).
- The 4 snapshots using those draws (`barchart-errorbar-bootstrap`, `barchart-points-dodge2`,
  `barchart-points-dodge-horizontal`, `barchart-points-options`) therefore differ between `rlang`
  versions, whereas their text and bars don't move (bootstrap: by about 0.01 px). They were re-recorded
  on 2026-11-02 with `rlang` 1.3.0, the laptop being on 1.2.0 and the desktop on 1.3.0 (R 4.6.0 and
  4.6.1, not the cause according to that NEWS; `jmvcore` 28.3 on both). If they fail again for no
  apparent reason, compare `packageVersion("rlang")` and `rlang::hash(c(1.5, 2.5))` on both machines
  before accepting anything, not the plot code. An earlier failure of the bootstrap snapshot
  (2026-10-28) was attributed to `jmvcore`, probably wrongly.

### Dependency graph has soft/transitive requirements

An `Import` in `DESCRIPTION` may not be called directly (`pkg::fun()`) anywhere in `R/` yet be
required at runtime by another dependency, and would break at render time if removed: `labelled`
(an optional dependency of `ggstats::gglikert_data()`, checked via
`rlang::check_installed("labelled")`, called from `likertplot.b.R`). The compiler installs the
`Imports` of dependencies, not their `Suggests`, so such a package must be declared here. Before
removing an Import that looks unused by a plain grep, check whether the package that *is* called
depends on it. (`fitdistrplus` was in this list, for `ggh4x::stat_theodensity()`: dropped 2026-11-26.)
(`GPArotation` used to be in this list — `principal.b.R` called it indirectly via
`getFromNamespace()` — but as of 2026-08-23 it's called directly as `GPArotation::Varimax()` etc.
in a `switch()`, so it's grep-visible like any normal import.)

`Hmisc` was dropped (2026-10-04): `ggplot2::mean_sdl()`/`mean_cl_normal()`/`mean_cl_boot()` all
call `Hmisc::smean.*()` under the hood, so `barchart.b.R`'s error bars now use its own
`private$.meanSd`/`.meanClNormal`/`.meanClBoot` (checked identical to the Hmisc versions) plus
`ggplot2::mean_se()` (Hmisc-free). Don't reintroduce `ggplot2::mean_cl_*`/`mean_sdl`/`median_hilow`
as `stat_summary(fun.data = ...)` anywhere without re-adding `Hmisc` to `Imports`. Likewise
`colorspace` was dropped (2026-10-04) in favour of `scales::col_mix()` (needs `scales >= 1.4.0`)
in `lollipop.b.R`. It was still installed transitively via `FactoMineR` (→ car → pbkrtest → doBy →
forecast) until `FactoMineR` was dropped (2026-11-26); no remaining Import pulls it in.

### Module size (findings of 2026-11-21; `ggpp`, `qqplotr`, `FactoMineR`, `ggforce`, `fitdistrplus`, `ggdist` dropped)

The 1.4.1 `.jmo` is 26.3 MiB compressed, 80 % bundled packages (jamovi's own `jmv` already provides
`ca`, `psych`, `GPArotation`, `car`, `emmeans`: those aren't bundled). Main groups: `FactoMineR` and
its closure (`DT`, `crosstalk`...) 5.8 MiB, legacy CA/MCA only, now dropped; `qqplotr` 6.2 MiB, of which 4.5 MiB
is `opdisDownsampling` and its closure (`pracma`, `foreach`...), called only with `down.sample`, which
`qqplot` never passes (`qqconf`: "ell" bands, `robustbase`: "ts" bands, both needed), now dropped; `labelled` 2.8
MiB (`haven`, `readr`, `vroom`, `tzdb`), needed unconditionally by `ggstats::gglikert_data()`; `ggpp`
2.2 MiB (with `xts`, `lubridate`, `timechange`, `polynom`), now dropped; `ggforce` 1.2 MiB, legacy PCA only, now dropped.
- **`ggpp` dropped (2026-11-21):** its positions were only a ggplot2 position plus a horizontal nudge.
  `raincloud`'s `position_jitternudge(nudge.from = "jittered")` and `boxplot`'s `position_dodgenudge()`
  (outlier labels, several variables + group) are now `vijNudgePosition(ggplot2::position_jitter(...) /
  position_dodge(...), x)`: a child of the given position whose `compute_layer()` calls the parent's
  (`ggproto_parent()`) then adds `x` (`transform_position()`); `force(x)` reads the nudge when the
  position is created, not at rendering. `layer_data()` identical to ggpp on ggplot2 4.x and 3.5.2
  (ggpp 0.6.0 and 0.5.8-1), no snapshot moved (`boxplot-severalVars-Groups-labels` was recorded with
  ggpp first). The legacy PCA's `position_nudge_center()` (radial nudge from the origin) became
  ggrepel's per-label `nudge_x = 0.2 * x / r`, `nudge_y = 0.01 * y / r` (`r` floored at 1e-5): same
  positions, except that a variable exactly at the origin is no longer nudged. Checked visually by the
  user in jamovi 28 (2026-11-21). The rebuilt `.jmo` went from 26.58 to 24.37 MiB.
- **Not done (user's decisions, 2026-11-21, confirmed 2026-11-26):** porting the legacy CA/MCA to `ca`
  like vijMulti, or copying vijMulti's analyses (results differ: axis signs, inertia table, Burt
  observation coordinates, and the MCA coordinates saved into the data set; old documents re-run on
  jamovi 28, so they would change silently; the aim is to keep old documents as they were); vendoring the used part of `qqplotr`
  into vijPlots (a 248-line draft matched `qqplotr` exactly on 480 cases, but too much code to maintain
  for the gain; superseded by the lighter replacement below). An upstream fix wouldn't help soon: jamovi freezes package versions per major release
  (2.7 bundles qqplotr 0.0.6, 28 bundles 0.0.7).
- **`robustbase` kept (user's decision, 2026-11-27):** 1.0 MiB compressed with `DEoptimR`, used only by
  `qqplot`'s "ts" band (`s_Qn()[[1]]` is the median; `Qn(finite.corr = FALSE)` = 2.21914 × the
  `choose(n %/% 2 + 1, 2)`-th smallest |xi - xj|). A 3-line `dist()` version matched robustbase (≤ 5e-8) but is
  O(n²): the band (1000 simulations) took 10 s at n = 2000 vs 1.5 s; the O(n log n) Croux-Rousseeuw port
  (~60 lines) was judged not worth 10% of the `.jmo`. `finite.corr = TRUE` was also considered and rejected:
  bands wider for small n (+15% at n = 10, +3% at 50), coverage unchanged (the simulation calibrates on the
  same estimator), and old documents would change. Still bundled besides: `ggh4x` (0.7, `mosaic`),
  `qqconf` (0.5, ELL band), and `labelled` with its closure (`haven`, `readr`, `vroom`, `tzdb`, `bit64`,
  `bit`, `clipr`: 2.8 MiB).
- **`labelled` kept (user's decision, 2026-11-27):** a `Suggests` of ggstats used only by `gglikert_data()`
  (`rlang::check_installed()`, then `var_label()`, overridden by our `variable_labels`, and `to_factor()`, a
  no-op on our factors). Copying `gglikert_data()` alone doesn't help (`gglikert()`/`gglikert_stacked()` call
  ggstats' own); dropping it means porting all three (~320 lines with `.prop_higher()`/`.prop_lower()`) or
  drawing the plot from ggstats' exported pieces. Not done: `likertplot` is one of the most used analyses,
  with no equivalent in other modules, and must stay very stable. Faking the package (stub `labelled`,
  `assignInNamespace()`) is out: it would affect every module in jamovi's shared R session.
- **`qqplotr` replaced (2026-11-22; user's decision):** no ggproto, no `qqplotr` in `Imports`. `.run()`
  computes each group's points, reference line and band (`private$.qqData()`/`.qqGroup()`/`.distFun()`:
  pure, adapted from qqplotr 0.0.7's stats, ELL band from `qqconf::get_qq_band()`, "ts" with
  `robustbase`) through `.qqPlotData()` (reads the options, `withr::with_seed(42, ...)` for the "boot"/"ts"
  draws), and stores `list(qq = ...)`; `.plot()` draws it with `geom_ribbon()`/`geom_path(linewidth =
  0.8)`/`geom_point()`, the P-P reference line with one `annotate("segment")`. Same data as qqplotr
  (≤ 2e-15); checked by the user in jamovi 28 and, before qqplotr was removed, by a test comparing both
  SVGs in 76 cases (group, detrend, Q-Q line, every band, 6 distributions). Only differences: the line's
  legend key drawn at 0.8 (qqplotr: the theme's width), `stroke-linejoin` in the band's key, and the P-P
  reference line drawn once instead of once per point (`qqplot-pp`, `qqplot-pp-band*`,
  `qqplot-band-grouped-qqline` were re-recorded for that, identical once these are normalised). **Old
  states:** a state without `qq` (`list(data, params)`, vijPlots <= 1.4.1, restored by jamovi 2.7.41, which
  has no `drop_state()`) is recomputed in `.plot()` by `.qqPlotData()` (tested). A note warns when "ts" is
  used with a non-Normal distribution (qqplotr computed it silently). `qqplotr` stays cited (`refs:`, help
  message), with `qqconf` (`00refs.yaml`: its JSS article). The rebuilt `.jmo` went from 24.37 to 19.43
  MiB (`opdisDownsampling` and its closure gone). Tests with jamovi 2.7.41's R: only the known
  differences listed under "Building and testing for jamovi 2.7".
- **`FactoMineR` replaced (2026-11-26; user's decision):** `R/legacyFactoMineR.R` holds FactoMineR 2.14's
  code (GPL >= 2, credited), reduced to what the legacy `corresp`/`multcorresp` call: `vijLegacyCA()`,
  `vijLegacyMCA()`, `vijLegacySvd()` (`svd.triplet()`), `vijLegacyDisjunctive()` (`tab.disjonctif()`,
  whose C code is rewritten in base R). Goal: old documents give exactly the same results, bugs
  included, so don't "fix" or modernise it. Besides removed branches, only rewrites of equal result
  (`fct.eta2()` without its NA filter, `tryCatch()` for `tryCatch.W.E()`, elements renamed by name);
  one theoretical difference: when both `svd(X)` and `svd(t(X))` fail, FactoMineR's buggy `eigen()`
  fallback returns `NA`s, the port errors ("Unable to compute..."). Results also no longer hold `svd`,
  `call$X`, `v.test`... (unread; smaller `.omv` states). Checked bit-identical to FactoMineR 2.14 on 27
  cases (CA: supplementary rows/columns, weighted table, null eigenvalue, contTable mode; MCA: Indicator
  and Burt, 0-3 supplementary variables, duplicate and `y`/`n` levels, odd names, n = 4, `poison`, `tea`)
  and to 2.11 (jamovi 2.7) up to 1e-16 on supplementary eta2. Shipped `.jmo`s had 2.14 (jamovi 28) and
  2.11 (jamovi 2.7), but the tests had been recorded with 2.16 (local library), which keeps only `ncp`
  eigenvalues: the two `corresp` inertia tests were corrected to 2.14's full table, and 14 snapshots
  re-recorded (ggrepel labels moved by <= 0.2 px), byte-identical to those of FactoMineR 2.14. Freed
  11.5 MiB uncompressed (`DT`, `FactoMineR`, `crosstalk`, `lazyeval`, `scatterplot3d`, `multcompView`,
  `ellipse`, `leaps`, `flashClust`). The rebuilt `.jmo` went from 19.43 to about 13.5 MiB, checked
  by the user in jamovi 28 (2026-11-26): half the 26.5 MiB of 1.4.x. The `factominer` reference and the help messages ("based on
  FactoMineR") are kept.
- **`ggforce` dropped (2026-11-26):** used only for the legacy PCA's unit circle, now drawn as in
  vijMulti: `geom_polygon()` on 721 points (`sin`/`cos`), as `geom_circle(n = 720)` did; snapshots
  unchanged. Frees `ggforce`, `tweenr`, `polyclip`, `systemfonts` (no other Import needs them).
- **`fitdistrplus` dropped (2026-11-26):** 4.0 MiB, declared only for `histogram`'s normal curve
  (`ggh4x::stat_theodensity()`, which lists it in `Suggests`). The curve is now
  `geom_line(stat = private$.statNormalDensity())`, a `StatDensity` child copying ggh4x 0.3.1's
  `compute_group()` with the closed-form MLE (mean, `sqrt((n - 1) / n) * sd`). fitdistrplus starts its
  `optim()` there and returns it (sd ≤ 1e-15 relative apart on 2000 samples); `layer_data()` equal to
  ggh4x (≤ 3e-15) with group, stack, facets, count and density; snapshots unchanged. One deliberate
  difference: a group whose values are all equal gets no curve (fitdistrplus's optimizer returned
  sd = 10% of |mean|, or 0.1, a meaningless curve). `ggh4x` stays, for `mosaic`'s
  `facetted_pos_scales()` (no ggplot2 equivalent).
- **To check: `ggh4x`'s CRAN status (noted 2026-11-27).** In the first session after 2027-01-09, or before
  any `.jmo` build, read https://cran.r-project.org/web/packages/ggh4x/index.html and tell the user
  what it says. On 2026-11-27, 0.3.1 (2025-05-30) carried "issues need fixing before 2026-12-11": one test of
  `weave_factors()` (unused by vijPlots) failed on R-devel only, with an issue (teunbrand/ggh4x#223) and a
  PR (#225) opened by the maintainer. On 2026-12-13, still 0.3.1, not archived, deadline moved to "before
  2027-01-09" (unchanged on 2026-12-19). Released `.jmo`s are unaffected (they bundle ggh4x, and jamovi runs R
  4.5/4.6). If it gets archived, a new build no longer finds it on CRAN: install it from the CRAN archive or
  GitHub, or replace `mosaic`'s `facetted_pos_scales()`. An untested idea: offset each facet's coordinates
  (facet k in [k, k+1]) so the free limits differ, then a `breaks` function finds the facet's centres from
  the limits and a `labels` function maps values to labels. Update or remove this note once it's settled
  (a new version published, or the package archived).
- **`ggdist` dropped (2026-11-27; user's decision, a slightly different look accepted):** `raincloud`'s
  `stat_halfeye()` is now `private$.cloud()`, a `geom_ribbon(orientation = "y")` (outline on the outer edge
  only) on `private$.statCloud()`: `stats::density()` over each group's own range, n = 501, Sheather-Jones
  `bw.SJ(method = "dpi")` as ggdist (`bw.nrd0()` when it errors, "sample is too sparse" on heavily tied
  data), same placement (base at `-justification`, height `0.9 * width`), same scaling: `after_stat()` sees
  the whole layer, so `max(density)` is the largest density of all clouds (ggdist's `normalize = "all"`).
  A tiny, tight group (2-4 close values: peak about 10 vs 2 for 40 normal values) therefore squashes every
  other cloud; frequent with "Ignore missing values" unchecked, the missing groups being small. Relative
  heights checked identical to ggdist's (≤ 0.1%) on such data: not a regression of the port. Kept as is
  (user's decision, 2026-11-27): scaling each cloud to its own max (ggdist's `"groups"`) was offered and
  declined, as heights would no longer compare the groups' concentration.
  Differences, compared side by side in jamovi by the user: no boundary correction (ggdist's "cdf" bounder
  and reflection), so the cloud tapers towards the data's ends instead of staying high; with groups
  overlapped (`groupTwo`) the outline is opaque (`after_scale`/`stage()` alpha for the colour failed on
  ggplot2 3.5.2) and groups are drawn in level order (ggdist: reversed); a group with a single value has no
  cloud (ggdist: a spike). The opaque outline was raised again by a review (2026-12-03, "Alpha = 0 no longer
  hides the clouds"): kept (user's decision), Alpha being enabled only with `groupTwo` to see overlapped clouds
  (not to hide them; it also sets the boxplots' fill), and a sharp outline keeping each shape readable. If ever
  asked: a `GeomRibbon` child overriding `draw_panel` (not `draw_group`, whose params would be dropped) with
  `data$colour <- scales::alpha(data$colour, data$alpha)` works on ggplot2 4.0.3 (prototype; 3.5.2 untested).
  `histogram`'s density curve (`geom_density()`, nrd0, not trimmed) was left as is.
  An exact port (bounded density, normalisation, outline alpha: about 90 lines, pixel-identical in 25 of 31
  cases) was rejected as too heavy. The `slab_color` aesthetic/scale/guide went with it; the 14 snapshots
  were re-recorded. Frees `ggdist`, `distributional`, `numDeriv`, `quadprog` (about 5 MiB uncompressed):
  the rebuilt `.jmo` is 10.6 MiB (11 121 400 bytes, checked by the user, 2026-11-27), against 26.5 for 1.4.x.
- **Compiler side (jamovi-compiler 0.3.5):** the example `.omv` files are bundled twice (copied to
  `data/` for jamovi, and installed by `R CMD INSTALL`, run without `--no-data`, into `R/vijPlots/data/`:
  every module with datasets, `jmv` included), and `--no-data` is ignored for dependencies installed
  as binaries (macOS/Windows), so `opdisDownsampling/data/` (3.5 MB) ships too. Reported by the user
  to jamovi (2026-11), **fixed in jmvtools 29.0** (2026-12-19: no `data/` under `R/` in the `.jmo`, and
  dependencies' `data/`, `help/`, `html/`, `doc/` are stripped). The compiler also copies the whole
  `build/R*-arm64-macos` folder into the module: delete it before rebuilding after dropping an Import,
  or the old packages stay in the `.jmo`.

### `qqplot`: with a group, everything is computed per group (2026-11-23; user's decision, a bug fix)

With a group, the points, the Q-Q line and every band were computed per group (ggplot2's `compute_group()`
did it for qqplotr, and `.qqData()` loops the same way), but the parameters were estimated, and the data
standardized, once on all the data (vijPlots passed `dparams`; qqplotr alone would estimate per group). Each
group was thus compared to the pooled law, and some bands contradicted the reference line: with the Q-Q line,
the bootstrap/ELL bands stayed on the pooled law while each line followed its group; with the identity line,
the "ts" band followed each group (it always uses the sample's robust centre/scale, `params` ignored).
- **Rule now:** with a group, the data are standardized and the parameters estimated **within each group**;
  only parameters entered by the user are common. No option: an "Estimate for each group" checkbox
  (`paramByGroup`, 2026-11-22) was tried and removed the next day, the user preferring one meaning (the
  superposition of the groups' own plots) announced as a bug fix. Old documents with a group and estimated
  parameters (or standardized data) change when re-run. In `.run()`: `byGroup` (group + estimated) gives
  `params` as a list named by non-empty level; `standardizeByGroup` (group + standardize) uses `stats::ave()`;
  per-group checks (n ≥ 2, non-zero variance, estimation) name the group, so a one-case group now errors
  (not with given parameters and no standardization); one table row per group (`group` column added in
  `.run()`, `combineBelow` on `var`).
- Each group is **exactly the plot of that group alone**: a test compares every group's part of `state$qq`
  with `qqplot()` run on the subset, in 9 cases (including given parameters + standardize). That needs the
  seed per group (`withr::with_seed(42, ...)` around each `.qqGroup()` call in `.qqData()`), so that the
  boot/"ts" draws don't depend on the other groups.
- **vs qqplotr** (checked 2026-11-23, iris, 29 cases, qqplotr 0.0.7 called with the same `dparams`): points
  and every band identical (≤ 4e-15), except boot/"ts" with a group, whose draws differ (seed per group;
  identical to qqplotr run on each group alone with `set.seed(42)`). vijPlots <= 1.4.1 set no seed: its
  boot/"ts" bands changed at every redraw.
- **Bands, discussed and left as qqplotr does them (user's decisions, 2026-11-23):** qqconf only knows the
  identity line (its `qq_conf_plot()` draws no Q-Q line); with the Q-Q line, the bootstrap/ELL bands stay
  around the law of `params`, not the line (small gap now that parameters fit each group). Possible fix not
  applied: `lower/upper <- intercept + slope * lower/upper` for boot/ELL (what pointwise/KS do, and
  `car::qqPlot()`'s envelope); a "Q-Q line" bootstrap (each replicate's own quartile line) would be the
  exact version. The "ts" band uses median/Qn, not `params`: no help sentence added (user's choice). Every
  band but "ts" assumes known parameters (conservative when estimated). qqconf's `"pointwise"` band (exact,
  beta order statistics) differs from qqplotr's (normal approximation, wider in the tails); its `"ks"` is
  the same. References: Loy, Follett & Hofmann (2016), Almeida, Loy & Hofmann (2018), Aldor-Noiman et al.
  (2013).
- **"One plot per group"** (`plotPerGroup`, 2026-11-23): the same state, drawn with `facet_wrap()` on the
  group instead of colors (`colorVar` NULL in `.plot()`: single color, gray band, no legend, palette
  disabled). Facets block copied from `histogram` (`facetBy`, `facetNumber`, label options) plus
  `facetFreeScales` (both axes together: x and y both depend on the group; a manual range keeps its axis
  common). A separate `facet` variable, exclusive of `group`, was tried first and dropped: the crossed
  `enable: (!facet)` / `(!group)` on the two `VariablesListBox` targets had no effect in jamovi, so both
  could be filled.
- **Review of 2026-12-03.** The "ts" band ignoring the given parameters, and boot/ELL staying on the law
  with the Q-Q line, were raised again: already decided above, left as is (raised a third time on 2026-12-22:
  only the help page was corrected, it said every band is around the line). Fixed: (1) with given parameters
  (no per-group checks), a one-case group crashed the bootstrap band (`apply()` turned the 1×B matrix into a
  vector: now wrapped in `matrix(..., n, B)`, identical for n ≥ 2) and the "ts" band (no scale with one
  value): the per-group checks (n ≥ 2, non-zero variance) now also run with a "ts" band. (2) The "MME" of
  the uniform was min/max (the MLE) and that of the log-normal the moments of the logs (≈ MLE): now
  `mean ± √3 sd` and `sdlog² = log1p((s / m)^2)` (exact for a tiny CV, where `log(1 + x)` gave 0), `meanlog = log(m) - sdlog²/2`; the uniform's MLE is min/max
  (computed by hand, `MASS::fitdistr()` has no uniform; it used to error). `s` stays `stats::sd()` (n - 1),
  like the other MME (user's decision, confirmed 2026-12-22: it is EnvStats' `mmue`; its `mme` and fitdistrplus
  divide by n, which for the normal is the MLE): standardized data then give exactly N(0, 1) / ±√3. Old documents
  with MME on a uniform or log-normal change when re-run.
- **No "ts" band with a non-Normal distribution (2026-12-22, 1.5.1):** it was drawn, wrong, with a warning; now only
  the warning. `private$.bandType()` alone decides which band is drawn: `"none"`, not `NULL` (`NULL == "ts"` is
  `logical(0)`, an error in an `if`). The entry can't be disabled in the UI (`enable:` is for the whole ComboBox).
- `MASS::fitdistr()`'s MLE (logistic, Weibull, gamma) raises "NaNs produced" warnings while `optim()`
  explores invalid values, more often on small groups (pre-existing; whether jamovi shows them not
  checked), avoided in the tests.
- **Audit of 2026-12-14 (1.5.0): simulated bands.** The tail-sensitive band (code taken from qqplotr) grew
  `sim` with `cbind()` in a loop and took `min` row by row with `apply()`: now one `rnorm(n * B)` draw
  (same stream, identical values under the seed) and `pmin()`. 30 s -> about 18 s at n = 10,000; what's
  left is mostly the 1000 `Qn()` calls. Memory still grows with n × 1000 (about 460 MB at n = 10,000), so
  the Bootstrap (Q-Q and P-P) and Tail-sensitive bands are refused above **10,000 observations per group**
  (user's decision, 2026-12-17; old documents above that now show an error). 1000 was considered:
  statistically sound (above it, Bootstrap gives the same band as Pointwise, the gaps being Monte Carlo
  noise of B = 1000), but it would break old documents that took 1-18 s. Limiting these bands doesn't
  shrink the state: it holds n points and n band rows whatever the method (about 370 KB compressed at
  n = 10,000 with any band). Thinning the stored band (about 500 rows, smooth) was mentioned, not done.
  `private$.checkpoint()` was not added: `.qqData()` also runs from `.plot()` (old states), where a
  restart is untested, and it would only help between groups. States saved by vijPlots <= 1.4.1 and
  recomputed in `.plot()` are not checked against the limit. A fallback with a warning instead of the error
  was considered and declined (user's decision, 2026-12-17): the exact order-statistic band (`qFunc(qbeta(...,
  i, n + 1 - i))`, what the bootstrap estimates, qqconf's "pointwise") would be a new method under the
  Bootstrap name; falling back to existing bands (Q-Q Bootstrap -> Pointwise, Tail-sensitive -> ELL, P-P
  Bootstrap -> ELL, simultaneous so wider) would draw a band the user didn't choose. The error asks them to.

### Avoid `do.call()`

Prefer a `switch()` (or direct `pkg::fun()` calls) over `do.call(getFromNamespace(x, "pkg"), args)`
or any other pattern that resolves a function to call by name at runtime. A `switch()` on a small,
explicit set of branches is just as flexible for dispatching on an option value, keeps every
callable function spelled out literally (grep-visible, no need for a defensive whitelist check —
see the "Dependency graph" note above for the `principal.b.R` rotation example this was fixed in),
and avoids `do.call`'s NSE/argument-matching quirks entirely.
Accepted (user's decision, 2026-11-25): `do.call()` on a function *object*, e.g. `qqplot.b.R`'s
`do.call(qFunc, c(list(p = probs), params))` (taken from qqplotr; `qFunc` comes from `.distFun()`'s
`switch()`, parameter names vary by distribution) and `do.call(rbind, list_of_dfs)`. Don't "fix" them.

### Checkbox labels

`histogram`'s "Show bins"/"Show lines"/"Show density" deliberately keep the leading verb (despite
jamovi's "name the thing, not the action" convention, applied in `boxplot`/`barplot`) to match
jmvPlots' histogram, which uses the same labels — don't "fix" them in response to an audit. See
the comment in `jamovi/histogram.a.yaml`.

### Translations (`jamovi/i18n/*.po`)

Regenerated via `jmvtools::i18nUpdate("<lang>")` (see `build.R`), which merges newly-extracted
strings into the existing `.po` file by exact string match — reusing one `msgid`/`msgstr` pair
across every `.a.yaml`/`.u.yaml` location where that exact English string occurs, even across
unrelated options. A new option that reuses a common short title (e.g. `title: Label`) silently
inherits whatever translation that string already has elsewhere, which may be wrong in the new
context (plural vs singular, different meaning) — check `grep -n '^msgid "<string>"$'` and read
every `#:` reference before trusting a shared translation. Long strings also wrap across
continuation lines (`msgstr ""` followed by quoted-string lines) — a naive per-line/per-block
regex check for empty translations will misreport every long string as untranslated; parse
`msgid`/`msgstr` by concatenating all consecutive `"..."` lines that follow the keyword.

### `likertplot`: only the plot is sorted and reversed (user's decision, 2026-11-05)

`sorting` and `reverseLikert` apply to the plot only: the frequency table and the comparison tests
keep the selection order, so `gglikert_data()` in `.run()` takes no `sort`. This undoes the alignment of
the table on the plot (`44a6fdf`, 2026-10-25), on purpose: don't align them again. Sorting in `.run()` put
the adjusted p-values of Mann-Whitney/Kruskal-Wallis on the wrong variable (rows in selection order,
p-values in sorted order), and gave a table/plot mismatch with `reverseLikert`. Rejected as too complex: a
`.reverseLevels` helper; reversing the table columns.

### `likertplot`: integer variables are treated as ordinal factors (user's decision, 2026-11-05)

`ggstats` merges the levels of several variables in order of first appearance: `q1 = 3-5`, `q2 = 1-3` gives
`3 4 5 1 2` (wrong centre too). "Tidy up levels" is the remedy, for every type: integer variables
(`commonClass == "integer"`, jamovi "Continuous, Integer") now go through the "Convert to integer" block
(ordered factor + `"values"` attribute, per variable), so `tidyUp` puts them on one sorted scale, and
`reverseLikert` needs no special case. Without `tidyUp` (unchecked by default), partial levels keep the
first-appearance order, as ordinal factors always did: accepted by the user, not a bug to fix again.
`tests/testthat/test-likertlevels.R` (kept, user's decision; order checks skipped without `tidyUp`) covers
partial, non-continuous, negative and zero-less levels, as integers and as labelled ordinal factors. Reduced on
2026-11-27 (user's decision) from 1760 tests (45 s) to 432 (17 s): 6 level sets instead of 11 (each complete set
dropped for its partial variant, "nested" and "low first" too), `toInteger` varied for factors only (integers go
through the conversion either way), one count check per run instead of one per level.

Two review findings left as they are (user's decisions, 2026-11-05), not bugs to fix again:
- With "Ignore missing groups", levels answered only by the excluded rows stay in the plot and table (empty),
  for integers as for ordinal factors: the scale belongs to the question, not to the rows kept.
- The Likert palettes (`scale_fill_brewer()`) have 11 colours at most: a 12th level gets no colour. Not
  interpolated with `vijExtendPalette()` as in the other analyses: a Likert scale with more than 11 levels
  makes no sense.

### `likertplot`: post hoc tests cite PMCMRplus only (user's decision, 2026-11-14)

The Dunn/Conover/DSCF code is adapted from PMCMRplus, so `pwTable` has `refs: - pmcmrplus` (entry in
`jamovi/00refs.yaml`). The 2026-11-09 audit also suggested citing the three methods' papers (Dunn
1964, Conover & Iman 1979, Critchlow & Fligner 1991): not done, PMCMRplus' documentation cites them.
A `refs:` on a table is shown only while that table is visible (checked in jamovi 28: only with the
post hoc tests checked). jmvcore's `setRefs()` (also in 2.7.35) could set refs from `.run()` if they
ever need to depend on an option.

### Planned for vijPlots 1.5: Pareto curve and lumping in `barplot` (user's decision, 2026-11-08)

Two independent `barplot` options, not implemented yet (feature freeze of 1.4.0):

- **Cumulative curve (Pareto)**: a cumulative-percentage line over the bars, rather than a new
  analysis (`barplot` already has decreasing sorting, aggregated data via `countsName`, weights and
  facets). **Decided (2026-11-25):** a real Pareto only: the curve needs `order: decreasing` (disabled
  otherwise). A general "cumulative curve" (also over an unsorted ordinal variable) was decided first,
  then dropped the same day after a literature search: a Pareto is sorted by definition (Ishikawa,
  Minitab, JMP, SAS, Excel); the cumulative frequencies of an ordinal variable are standard, but drawn
  in a separate step plot in textbooks, the overlay on bars having no name or rules outside Pareto;
  over an unsorted nominal variable the curve means nothing. Could be widened later if users ask.
  No group variable, not stacked, **no facet** (disabled otherwise). Facets were implemented first, with
  the global order (Minitab's default for a Pareto "By" variable), then removed the same day (user's
  decision): a facet's bars didn't decrease, so its curve wasn't a Pareto (hard to read), and they
  needed exceptions (percent axis only, one N per facet, cumulative sums per facet, a category absent
  from a facet). A per-facet order (Minitab's "independent" option) would be the right way if ever asked.
  **Plan for per-facet Pareto curves (2026-11-25, not done: "later", user's decision).** Prototyped outside
  the module (`mpg`, class by drv, percent axis): each facet becomes a real Pareto, each curve ends at 100%
  (`StatProp` already computes the percentages per facet), a category keeps its colour across facets.
  - `.run()`: an axis key `.X` = (facet, category), levels ordered within each facet by decreasing count,
    "Other" then NA last, ties by the global order; `.CUM` per facet with `stats::ave()`. `.X`/`.CUM` become
    reserved names.
  - `.plot()`: bars, labels and curve map `.X` on x; `facet_wrap(scales = "free_x")`;
    `scale_x_discrete(labels = <named vector key -> category, "(Missing)" for NA>)` with `drop = TRUE`
    (with `drop = FALSE` every facet would show every key).
  - Frequency table: its "Cumulative %" must follow the same per-facet order, or it contradicts the curve:
    `vijFrequencyTable()` (shared with `piechart`) needs a per-facet order. The most delicate part.
  - UI: drop `!facet` from the option's `enable`. Tests: per-facet order, Other/NA last, `.CUM` reaching 1
    per facet, axis labels, stable colours, table aligned on the curve, a snapshot.
  - Decisions to take: (A) what triggers the per-facet order: the Pareto checkbox itself (a "curve" option
    reordering the bars: surprising) or a new sorting choice "Decreasing (within facets)", useful without
    the curve; (B) count mode: percent only with a facet (simple), or free y per facet with a secondary % axis
    per panel via `ggh4x::facetted_pos_scales()` (heights no longer comparable, much more complex: not
    recommended); (C) categories absent from a facet: dropped (today, with a facet, every category shows in
    every facet) or kept at 0 at the end.
  - Limits seen on the prototype: bars of different widths across facets (equal panel widths, different bar
    counts; `facet_grid(space = "free_x")` isn't usable with our `facet_wrap()`, ggh4x's `facet_wrap2()`/
    `force_panelsizes()` would be needed); axis labels overlap sooner; a category is harder to compare
    across facets, as its position changes.
  - Cost: about 40-50 lines plus tests, and a change to `vijFrequencyTable()`. Modest gain: wait for a
    user request.
  **Also decided (2026-11-25):**
  - With `yaxis: percent`, bars and curve share the left axis. With `yaxis: count`, the curve is drawn
    in cumulative counts on the left axis (0 to N, the classic Juran/Minitab layout, bars looking small
    as in the `mpg` prototype: accepted) with a right-hand % axis, `sec_axis(~ . / N)`.
  - No 80% reference line for now.
  - Cumulative sums computed in `.run()` (sorting and lumping are already there), in the
    final bar order: "Other" last, then `NA` ("(Missing)" in `.plot()`, after sorting; `fct_infreq()`
    leaves `NA` out of the levels), so the curve ends on them, as a Pareto should. Only when the
    option is checked. No guard for old states: they come from documents without the option (FALSE),
    and checking it clears the state and re-runs `.run()` (the Image has no `clearWith:`, so any
    option change does); keep that true if a `clearWith:` is ever added.
  - An empty level shown on the axis (unused level retained by jamovi, or all weights/counts 0) has no
    row after `dplyr::count()`: the curve crossed its slot rising, when missing values followed. So
    with the curve, `count(.drop = FALSE)` gives it a 0 row in `.run()`, and `.plot()` keeps the 0 rows
    for the curve only (`ggplot()` gets `plotData[plotData$.COUNTS > 0, ]`, the curve layers `data = plotData`),
    not for the bars and labels: in count mode a 0 row draws a flat bar (visible
    with a border colour) and a "0" label. Chosen over a separate curve data.frame built in `.plot()`
    (`tapply()` over the levels, like the frequency table), as easier to extend to per-facet curves.
  - Drawing: one point per bar at its horizontal centre (height = cumulative %), joined by segments,
    starting at the first bar (Minitab), not from 0 at the left edge. No % labels on the points.
  - Vertical bars only: disabled with `horizontal`.
  - The `pareto` CheckBox is a child of `order_decreasing` (kept there rather than in "Plot Options", user's
    decision): jamovi then lays "Decreasing" out as a group (CSS `titled-group`, 5px extra margin), so it
    sits lower than "None"/"Increasing", as "Percent" does under "Count". Giving "Increasing" an empty
    `children: []` to match was tried and looked worse in jamovi: dropped.
  - `yTicks`/`yGridLines` apply to the main (left) axis only, not to the secondary % axis. `yHideAxis`
    should hide both (`axis.line.y.right`/`axis.ticks.y.right` inherit from `vijHideAxis()`'s
    `axis.line.y`/`axis.ticks.y`, unless a theme sets them: to check on the 4 jamovi themes). A manual
    y range below the total (100% or N) cuts the curve (`coord_cartesian()` clips): accepted, the user
    chose the range; the secondary axis follows the left one.
- **Lumping of small categories** ("Group categories below X%", or top n): `forcats::fct_lump_prop()`/
  `fct_lump_n()` (`fct_lump()` itself is superseded), with `w = .COUNTS` and a translated
  `other_level`. `NA` is not lumped (stays "(Missing)"). Sorting by `fct_infreq()` would rank the
  "Other" level by its count: move it last afterwards (`fct_relevel(f, other, after = Inf)`), before
  "(Missing)". Useful beyond the Pareto (variables with many categories). **Done** (2026-11-18),
  see below.

### `piechart`/`barplot`: combining small categories (2026-11-18)

`barplot` (same options, section and code) also lets the user choose the variables: `lumpRows`
(category axis) and `lumpColumns` (group), both unchecked by default (user's choice, 2026-11-19),
each lumped over all the data with the same settings. The checkboxes turn lumping on, so `lump` has
no "None" in `barplot` (`auto`/`prop`, default `prop`; the UI puts them under the checkboxes, as
"Method"); `piechart` keeps "None". Its `"lumped"` attribute holds the *names* of
the lumped variables (piechart's is TRUE/FALSE). The "Other" color applies to the fill variable
(category without a group, group otherwise) when it was lumped: a lumped category with a group is
just an axis tick. It has no effect with "Single color" (fill fixed in `geom_bar`, "Other"
included: user's choice); the UI's `enable:` follows the same rule.

"Small Categories" section (`lump`: none / auto / prop + `lumpProp` %, `lumpLabel`, `lumpColor`).
In `.run()`, the lumping is done on `weighted$data` (one row per case) **before** the existing
`dplyr::count()`, which then sums the "Other" rows: no second count (user's choice, simpler).
The lumping itself is the shared `vijLumpLevels()` (`utilsData.R`).
`auto` = `fct_lump_lowfreq()` (lumps while "Other" stays the smallest: can take a large category
too), `prop` = `fct_lump_prop()`, both with `w = .COUNTS`. Over all the data, not per facet (same
categories in every facet). `NA` is never lumped (forcats leaves it `NA`); the proportions'
denominator includes the missing values' weights when they are kept, like the slices.
- **At least 2 categories with cases** must be lumped (`nlevels(droplevels(g)) <
  nlevels(droplevels(f))`): forcats (`fct_lump_prop`/`_n`/`_lowfreq`, also the superseded
  `fct_lump`) would otherwise rename a single one "Other".
- **Empty levels** (an unused level kept by jamovi's "Retain unused levels in analyses", or a
  category whose counts/weights are all 0: jamovi doesn't trim those, and `vijWeightedData()`
  drops zero-weight rows) are absorbed into "Other" when lumping happens, and shown in the legend
  (`drop = FALSE`) when it doesn't, as with "None". Checked by the user in jamovi (2026-11-18):
  the intended behaviour, don't change it. Rejected: dropping them whenever a mode is chosen (would
  ignore jamovi's option), and lumping only non-empty levels then re-adding the empty ones (a
  0-count category would stay outside "Other").
- "Other" is moved last after sorting, and `attr(plotData, "lumped")` (TRUE/FALSE) tells `.plot()`
  it was lumped. Set just before `setState()` and read first thing in `.plot()` (`isTRUE()`: FALSE
  for older states), so that no data operation can drop it. An attribute rather than a list state
  (user's decision, 2026-11-18): a list would change the state's shape, and jamovi 2.7 restores the
  state saved in an `.omv` (a data.frame for vijPlots <= 1.4.1), so it would need compatibility code;
  a `.OTHER` column was also considered. Its color:
  `vijColorScale(..., lastColor = )` (new optional argument: last level gets that color, the palette
  is computed for `n - 1`; an explicit `NA` level isn't counted in `n`). With the jmv palette, the
  other slices' colors may change, since `jmvcore::colorPalette(n)` depends on `n`.
- Empty `lumpLabel` = translated `.("Other")` ("Autres"), computed in `.run()`: saved in the `.omv`
  in the run's language (same trade-off as `likertplot`'s missing group).
- Tests: `test-utilsData.R` (`vijLumpLevels()`), and the "lump" tests at the end of
  `test-piechart.R`/`test-barplot.R` (state, table, "Other" color read from `layer_data()`, one
  snapshot each).

### `barplot`: percentages "Of total" (2026-12-19, 1.5.1)

`percentWithin` has a third value, `total`, now the **default** (was `group`): stacked + percent + "Within
groups" piled up percentages of different denominators (bars adding up to 200 % with 2 groups). `total` is also
the default of `jmv::contTables`' bar plot, SPSS and SAS. "Within groups" remains the right choice for grouped bars with
groups of different sizes. Saved documents hold the option, so they keep their setting (checked in jamovi 29).
- No combination is forced or disabled (user's decision): forcing "Within categories" when stacked was considered
  and dropped; the help page warns about stacked "Within groups".
- Frequency table (`ofTotal` of `vijFrequencyTable()`): one block per category, its Total being the height of
  the stacked bar, a last overall Total row (one per facet, as the plot's percentages), no "Cumulative %".
- **Count mode has the same table as "Of total"** (user's decision, 2026-12-20; it was blocks within groups): same
  plot up to the y scale, so same table, and `percentWithin` is disabled there. Rule: the table follows the bars
  (one block per category), except "Within groups", whose percentages need a block per group. Documents with a
  group, counts and the table change when re-run (percentages and layout, not the counts). No group: unchanged.

### `barplot`: "Overall (all categories)" (2026-12-20, 1.5.1)

`overall` (checkbox in "Plot Options", unchecked by default; first placed under "Within categories", which made the
"Y-Axis" block too heavy: moved, user's decision) adds the margin of the crosstab as a last category:
the distribution of the groups over all the categories, per facet. `private$.overallBar()`: a group, percentages, within
categories (stacked or grouped bars); ignored otherwise.
- **Within categories only, to start (user's decision):** there, Overall is just an axis tick, with no colour, legend entry
  or conflict with "Other". In counts or "Of total" it would be the sum of the other bars. "Within groups" with grouped
  bars also makes sense (an extra group) and could follow: to decide then, its colour next to "Other"'s (`lastColor =`
  handles one special level) and its place after "(Missing)". Meaningless within groups when stacked. `mrcrosstabs`
  already has a similar `overall` column in its table.
- Rows added in `.run()` after sorting and lumping, so the state and the frequency table (one more block) follow with no
  change to `vijFrequencyTable()`. The missing category becomes a text level there (saved in the run's language, like
  "Other"): a real `NA`, or an `NA` level, is always put last on the axis by ggplot2, after Overall.
  `make.unique()`: a category already named "Overall" or "(Missing)" is not merged ("Overall.1").
- **A quarter of a bar of space** before it, through `scale_x_discrete(palette = )`: the `n` positions of the categories, the last
  one at `n + 0.25` (0.5 was tried: too far, user). Preferred to a dashed line (user's reservation) and to a whole empty category (looks like a category
  without cases). `palette` isn't in jamovi 2.7's ggplot2 3.5.2 (an error there), hence the version test: no space on 2.7.
  Remove the test when 2.7 is dropped.
- Label `.("Overall [category]")`: the context gives "Ensemble" in French, "Overall" alone being "Globalement"
  (`mrcrosstabs`, `likertplot`).

### Appearance options (findings of 2026-10-29 to 2026-11-21)

**Theme and font options: added, then removed (user's decision, 2026-11-23).** A per-analysis `plotTheme`
(jamovi's 4 themes + ggplot2's Bw/Light/Linedraw/Dark) and `fontFamily` (default/sans/serif/mono) were
added to the 15 visible analyses (commit `d164f3d`, 2026-11-20/21), then removed because jamovi's
developers don't want per-analysis appearance options. Never released, so no `.omv` holds them. Removed
along: `vijPlotTheme()`/`vijFontFamily()` (`utils.R`, copied to vijMulti), the `family =` of the text
layers, `piechart`'s `panel.border` blank (with a global SPSS theme the pie has its frame again, as in
1.4.1), the tests and 3 snapshots; `vijGridLines()` takes the theme name again. `renderedPlot()` stayed,
in `tests/testthat/helper-render.R` (used by `qqplot`/`scatterplot` tests). Don't propose them again
unless jamovi's stance changes. What was learnt, should a font or theme ever come back:

- **Font: what reaches what.** `theme(text = element_text(family = ))` reaches titles, axes, legend and
  strips (`vijTitleAndLabelFormat()` never sets `family`). Not the text layers: `geom_text`/`geom_label`
  follow only `theme(geom = element_geom(family = ))` (ggplot2 4.0 only, not the 3.5 of jamovi 2.7,
  `minApp: 2.7.1`), ggrepel has `family = ""` hard-coded, and `ggstats::gglikert()`'s labels/totals take
  no family argument (settable on the built layers, `layer$aes_params$family`). So every text layer
  needs an explicit `family =` (16 layers in 9 analyses; `histogram`'s two are built in
  `private$.summaryLine()`). Avoid `update_geom_defaults()`: global state in jamovi's long-lived R
  session. Use the generic `"sans"`/`"serif"`/`"mono"` only. vdiffr writes `font-family: sans` whatever
  the family: snapshots don't show the font.
- **Themes.** A complete theme added *after* `ggtheme` replaces jamovi's theme and keeps its palette
  scales. `jmvcore::theme_*(16)[[1]]` gives a jamovi theme regardless of the preferences;
  `jmvcore::theme_spss()` still calls `element_rect(size =)` (deprecation warning, jmvcore 28.3; reported by
  the user, fixed upstream on 2026-11, not released yet: probably jamovi 28.19). ggplot2 themes need `base_size =
  16` (line widths, ticks and margins derive from it; text sizes are all set by
  `vijTitleAndLabelFormat()`) and jamovi's 15 pt `plot.margin`. Near-duplicates at size 16: Classic ≈
  jamovi, Gray ≈ Hadley (`theme_hadley` is `theme_gray()` with jamovi's margins), Minimal ≈ Minimal
  (jamovi). `likertplot` ignores `ggtheme` (ggstats applies `theme_light()`).
- **Global text size: rejected (user's decision, 2026-11-20).** A `textScale` factor multiplying every
  size was considered: redundant with the per-element sizes every module already exposes (`barplot`:
  title, subtitle, caption, axis titles and labels, legend, facets, value labels), and the displayed
  sizes would no longer be the real ones (14 × 120 % = 16.8).
- **Background colour, `ink`/`paper`: abandoned (user's decision, 2026-11-27)**, like the theme option
  (a per-analysis appearance setting); findings of 2026-11-21 kept for reference. ggplot2 4.0's themes take
  `ink`/`paper`/`accent` (derived colours: grid, panel, strips, layer defaults), absent from ggplot2 3.5
  (jamovi 2.7) and from `jmvcore::theme_*()`. In 3.5 the same can be done element by element
  (`plot.background`, `panel.background`, `legend.background`, `legend.key`, `strip.background`; derived
  colours with `scales::col_mix()`): an opaque `plot.background` does show over the device's white. The
  real limit is the ink: text, axes and `textColor` stay dark, so only light backgrounds are readable.
  jamovi's `type: Color` option (ColorPicker, `#rrggbb` string, no alpha) needs jamovi 28.14+
  (`minApp: 28.14.0`) and jmvtools 28.17+ to compile (installed: 28.4). The generated `.h.R` calls
  `jmvcore::OptionColor`, which jamovi 28.17's bundled jmvcore 28.3 has but jamovi 2.7.41's jmvcore
  2.7.35 hasn't, nor the jmvcore "28.3" of the R library (same number, older build: tests would need
  it updated): one Color option would break the whole analysis on 2.7 (true of any
  Color option, not just a background one); a `String` option holding a colour name or hex code
  (checked with `grDevices::col2rgb()`) works on both.
- **Transparent background: impossible from the module.** The white comes from jamovi's graphics
  device, not from ggplot2: the exported SVG starts with a `<rect>` larger than the `viewBox`
  filled in white, identical with and without a transparent `plot.background` (tested on
  `barplot`), and the copied PNG is RGB without an alpha channel. It would need a jamovi-side
  change (device opened with `bg = "transparent"`).
- **Vector mode (`mode: vector` of the `Image` results item): not worth it** (tested on
  `barchart`). jamovi's copy gives a PNG anyway (the clipboard holds only raster formats and an HTML
  `<img>` with the PNG in base64), and right-click -> SVG export already works on the PNG plot
  (text drawn as glyph paths, so no font problem). The only gain left is sharpness when zooming on
  screen, against heavier `.omv` files and slower display for plots with many points.

### Hide small % labels (`barplot`, `mrcrosstabs`, 2026-11-02)

`barplot` and `mrcrosstabs` have a `hideLabelsBelow` option ("Hide % below 5%", a child of the "Value
labels" checkbox, enabled only with `showLabels`, percentages, and stacked bars or `labelPosition`
middle). Kept as is (user's decision, 2026-11-03): not extended to `mrfrequencies`, where it would be
of much less use, nor to counts.

- **Rule kept (simple version):** only the *percent* labels are hidden, when the displayed value is
  below 5%, and only when the label sits over its bar (`labelPosition == "middle"`; stacked bars
  always do). Labels above the bar are never hidden. Counts are never hidden. It is done in the
  `label` aesthetic with `na.rm = TRUE` on the text layer, the same mechanism as `piechart`'s
  small-label hiding: `ifelse(after_stat(prop) < threshold, NA_character_, ...)` in `barplot`, in
  `valueLabel()` in `mrcrosstabs`, whose plot has an explicit `clearWith:` listing the option.
- **Why not counts:** with a group variable, `after_stat(prop)` is the share within the group or the
  category (depending on `percentWithin`), which is not the bar's share of the plot, so a
  "count < 5%" test would hide the wrong labels. Tried both on a small-groups CSV and on the demo
  file (Age x Sex), where the denominators behave in opposite ways.
- **The other analyses:** `likertplot` has the same title and child layout, on `ggstats`'
  `labels_hide_below`: unchecked, it still hides below 1%. `piechart` keeps "Hide labels below 5%", on
  every label type, a slice's share being well defined. `mosaic` has no option: a fixed filter
  (`.PERCENTAGE > 0.05 & .XWIDTH > 0.05`) on all its label types, so labels don't overflow small cells.
- The `showLabels` title of `barplot`, `mrcrosstabs` and `mrfrequencies` (one shared `msgid`) was
  renamed "Count labels" -> "Value labels" ("Étiquettes des valeurs"), since it covers counts and
  percentages alike.

### Hide axis (every visible analysis with axes, 2026-11-07)

`barplot`, `mrfrequencies`, `mrcrosstabs`, `barchart`, `lollipop` (hiding + baseline expansion);
`histogram`, `areachart`, `boxplot`, `raincloud`, `linechart`, `scatterplot`, `qqplot` (hiding only);
`mosaic` through its own global `hideAxes` (see below). Not concerned: `piechart` (no axes),
`likertplot` (its own `ggstats` theme).

A "Hide axis" checkbox per axis (`xHideAxis`/`yHideAxis`, under "Grid lines" in the Axes panel), on
the displayed axis like the other Axes options (with `coord_flip()`, theme elements follow the
displayed axes). `vijHideAxis(x, y)` (`utilsPlots.R`), added right after `vijGridLines()` (so after
`ggtheme`), hides the axis line and the ticks but keeps the axis text. Minimal and hadley already
draw no axis line, and minimal no ticks either: the option then changes nothing there.

- **Ticks are transparent, not `element_blank()`, on purpose:** a blank tick also drops its length,
  which brought the labels ~4 px closer to the bars. A transparent tick keeps the layout of the
  shown axis (same panel rectangle, checked on the snapshots). Don't "simplify" it back.
  **With `inherit.blank = TRUE`** (suggested by the user, 2026-11-07): the minimal theme's ticks are
  `element_blank()`, and a plain transparent tick overrode them, moving the labels 4 pt *away* from
  the panel; it now stays blank there. Checked on the 4 jamovi themes (default, minimal, hadley,
  iheartspss); `test-utilsPlots.R` covers it with `calc_element()`. jmvcore's `theme_*()` return a list
  (theme + scales): add it to a plot, as `.plot()` does, not to a theme (`theme + list` adds nothing).
- **Expansion** (`barplot`, `mrfrequencies`, `mrcrosstabs`, `barchart`, `lollipop`: a discrete
  category axis, no vertical grid lines under the bars; the other analyses have the hiding alone,
  see `histogram`/`areachart` below): when the *category* axis is hidden (`xHideAxis` vertical,
  `yHideAxis` horizontal), the value axis gets no lower expansion, so the bars start at the baseline:
  `expansion(mult = c(expandLow, expandHigh))`, `expandLow` 0 or 0.05, `expandHigh` 0.1 with labels
  at the top (never when stacked) else 0.05. **Automatic range only:** a manual range keeps
  `waiver()`, because `coord_cartesian(ylim = )` expands its limits with the scale's expansion (a
  2-8 range showed 1.7-8.3, then 2-8.6 with the axis hidden, before this was fixed).
- **`barchart`: no lower expansion only when nothing is drawn below 0** (bars, error bars `.YMIN`
  when drawn, observations `.PY`): otherwise the bars don't start at the bottom of the panel anyway,
  and the lowest element would touch its edge. The lower margin of negative bars' labels (`expandLow =
  expandHigh`) still comes first. All-negative bars (baseline at the top) are not handled: the 5%
  margin stays. A numeric test (`ggplot_build()` value range) covers each case.
- **`histogram` keeps its lower margin, like `areachart` (user's decision, 2026-11-07):** its x-axis
  is continuous, and with no margin the bins hid the vertical grid lines down to the panel's edge.
  A no-margin rule (`xHideAxis`, automatic y range) was applied, then removed; the expansion code is
  back to what it was before the option. A test checks that hiding the axes leaves the y range
  unchanged, with and without the summary line's label.
- **`lollipop`:** `baseline` = category axis hidden, automatic range, not "Min-Max" (its segments go
  from the minimum to the maximum, not from 0), and every `.Y` **above** 0 (`!any(.Y <= 0)`): a dot
  on 0 (frequent in "Values" mode) would lie on the panel's edge, cut in half, or with `clip = "off"`
  over its category's label (seen by the user with `dotSize = 20`, 2026-11-07). The first version
  switched clipping off instead; no longer needed, the coords are back to what they were. A big dot
  close to 0 can still be cut by the bottom edge, as without the option (5% margin): not handled.
  Numeric test as for `barchart`.
- `mrfrequencies`/`mrcrosstabs` list both options in their plot's `clearWith:`.
- **`areachart` keeps its lower margin (user's decision, 2026-11-07):** with no margin, the areas
  hid the vertical grid lines down to the panel's edge, whereas over a 5% margin they show under
  the areas, as on `linechart`. A no-margin rule (x-axis hidden, automatic range, no value below 0)
  was applied, then removed; 2% was also shown and not kept. A test checks that hiding the axes
  leaves the y range unchanged, in the 3 positions.
- **`scatterplot` with "Plot frame" (`plotBorder`):** the two options combine with nothing added.
  `vijHideAxis()` comes before the frame's `theme(axis.line = element_line(linewidth = 0), panel.border
  = ...)`, which sets the parent `axis.line` and so leaves our blank `axis.line.x/y` alone: the frame
  stays, the hidden axis loses its ticks, its text stays (snapshot `scatterplot-hideaxis-border`).
- `linechart`, `scatterplot` and `qqplot` were first classed "little use" (2026-11-07), then added:
  the axis text stays readable.
- **`mosaic` keeps its own global `hideAxes` (user's decision, 2026-11-07)**, in its main options,
  not the Axes panel: it hides both axes *and* sets the expansion to 0 on both, so that the tiles fill
  the panel, a whole look with no meaning per axis (the tiles touch all four edges; no grid lines
  there). Replacing it by `xHideAxis`/`yHideAxis` would also drop the setting from old `.omv` files.
  It now goes through `vijHideAxis(x = TRUE, y = TRUE)` (it had blank ticks: the category labels
  were ~4 px closer to the tiles); its panel is now that of `mosaic-basic`.

## Testing

Each test file (`tests/testthat/test-<name>.R`) exercises two levels:

1. **State checks** — call the exported `<name>(...)` wrapper and assert on
   `results$plot$state` (the data frame `.run()` staged before rendering).
2. **Visual snapshots** — call `<name>(...)$plot` (a jmvcore `Image` results object) and pass it
   to `expect_plot_snapshot(title, fig)`, defined once in `tests/testthat/helper-vdiffr.R`.
   Printing that `Image` object triggers its real `.render()` pipeline (resolving the actual
   global theme/palette), so this exercises the same code path jamovi itself uses rather than a
   hand-built fake theme. `renderedPlot(results)` (`tests/testthat/helper-render.R`) renders it the
   same way and returns the ggplot drawn, for tests that inspect its layers or theme.

`expect_plot_snapshot()` skips the real `vdiffr` pixel/SVG diff when `Sys.getenv("CI")` is truthy
(rendering is still exercised as a smoke test, just not compared), since SVG output isn't
reproducible across OS/font/graphics-device combinations; the full visual diff only runs locally.
Locally, `vdiffr`/snapshot-based checks also no-op unless `NOT_CRAN` is set truthy — call
`Sys.setenv(NOT_CRAN = "true")` before running tests interactively, or they'll silently skip.
When several test files run in parallel, `principal-labelvar` may fail (2026-12-22): ggrepel stops placing labels after
0.5 s (`max.time`), so their positions depend on the machine's load. Run `test-principal.R` alone before concluding.
`vdiffr` is deliberately not in `Suggests` (removed 2026-11-21): the jamovi compiler installs
`Suggests` into the `.jmo` like `Imports` (0.24 MiB for nothing at runtime). Install it in the local
R library on each machine (`install.packages("vdiffr")`) to run the visual snapshots.
Review new/changed snapshots with `testthat::snapshot_review("<name>")`, or accept blind with
`testthat::snapshot_accept("<name>")` (or by renaming the generated `*.new.svg` over the
reference file under `tests/testthat/_snaps/<name>/`).
