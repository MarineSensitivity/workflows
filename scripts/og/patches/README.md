# msens patches to the OBIS SDM pipeline

The [Marine Sensitivity Toolkit](https://marinesensitivity.org) (MST) needs open, global distribution models for
about 19,000 marine species in US waters that have no published OBIS model yet. We want to fit them with OBIS's own
framework, unchanged in method, so the results sit beside the published
[OBIS / MPA Europe models](https://doi.org/10.25607/obis-sdms-2026) as the same kind of product.

Before running 19,000 species we ran seven (six sea turtles and the North Atlantic right whale) on a Mac mini and
compared them with the models OBIS has published for the same species. To do that we needed eight small changes to
the two upstream repositories. They are kept here as patch files. Nothing is pushed to `iobis` and there is no public
fork: **every one of them is offered back, in whatever form is useful** (see [What could go upstream](#what-could-go-upstream)).

| folder | upstream | licence |
|---|---|---|
| `mpaeu_sdm/` (6 patches) | <https://github.com/iobis/mpaeu_sdm>, the pipeline | CC-BY-IGO-4.0, Intergovernmental Oceanographic Commission of UNESCO |
| `mpaeu_msdm/` (2 patches) | <https://github.com/iobis/mpaeu_msdm>, the `obissdm` package | MIT, obissdm authors |

The patches do four things:

1. **Run the pipeline on one machine** instead of OBIS's cluster (cores, paths, scenarios, two small bug fixes).
2. **Make a run repeatable and checkable**: a seed per species, and two "pins" that feed a run the published model's
   own fit points and predictor set, so an installation can be tested against a published model.
3. **Keep more of what a fit already computes**: the held-out prediction of every row in every cross-validation
   fold, a manifest of exactly what was run, and progress marks while it runs.
4. **Open two choices as options**: where the background points come from, and which depth layers are used.

What that bought, in four numbers:

| question | answer | where |
|---|---|---|
| Does the pipeline on our machine give back a published model? | Yes. Leatherback ensemble, cell by cell: **r = 0.977** over 17.1 million cells | [section 1](#1-check-an-installation-against-a-published-model) |
| Does the choice of background matter? | A lot. With the species' own order as target group the loggerhead scores **AUC 0.42** on the held-back records, and the cross-validation gate still accepts it (Boyce 0.94) | [section 4](#4-draw-the-background-from-a-target-group) |
| How strict is the P10 threshold outside the training data? | It keeps 90 % of the fit points by construction, and **58 %** of leatherback presences in blocks the model has not seen | [section 3](#3-keep-each-folds-held-out-predictions) |
| Where does the time of a long fit go? | Maxent tuning: **18 h 19 of 19 h 21** for the loggerhead; random forest took 7 minutes | [section 6](#6-follow-a-long-fit-and-audit-it-afterwards) |

A longer write-up of the seven-species trial, for non-modellers, is
[The OBIS-method trial, explained](https://marinesensitivity.org/workflows/obis_method_explained.html); every run
side by side is in [obis_range_compare](https://marinesensitivity.org/workflows/obis_range_compare.html).

## The patches at a glance

| patch | what it changes | how it is switched | changes a default? |
|---|---|---|---|
| `mpaeu_sdm` 0001 | cores, algorithms and result paths from the environment; current period only; a seed per species; writes the fold predictions and a manifest; `polars` no longer loaded | `OG_CORES`, `OG_ALGOS`, `OG_SCENARIOS`, `OG_OUT`, `OG_ACRO`, `OG_SPECIES` | yes: 8 cores, current only, seed = AphiaID, extra output files |
| `mpaeu_sdm` 0002 | pins: take the predictor set and/or the fit points from a published run; `progressr` off | `OG_HYP_FROM`, `OG_FITOCC_FROM`, `OG_PROGRESS` | only `progressr` (off) |
| `mpaeu_sdm` 0003 | target-group background (fit, evaluation absences, bootstrap); depth-layer override; the seed also fixes the random-number generator | `OG_BG_FROM`, `OG_HAB_DEPTH` | no |
| `mpaeu_sdm` 0004 | cleaning up a species deletes only this run's folder, not other runs of the same species | none | yes (a fix) |
| `mpaeu_sdm` 0005 | progress marks: one line per pipeline step, and per algorithm, while a species is being fitted | none | yes: one small extra file |
| `mpaeu_sdm` 0006 | the manifest also records the two pins | none | no |
| `mpaeu_msdm` 0001 | `sdm_module_maxent()`, `_rf()` and `_xgboost()` return the held-out and in-fold predictions of the selected tuning | `options(obissdm.cvpred = FALSE)` switches it off | yes: two extra list elements |
| `mpaeu_msdm` 0002 | `plot.sdm_respcur()` works with current `dplyr` | none | yes (a fix) |

With no option set, the models are fitted exactly as OBIS's code fits them. What differs by default is listed in
[What changes when nothing is set](#what-changes-when-nothing-is-set).

In the text below our runs have short names, which are also the `model=` folder names of their outputs:

| run | fit points | background | species |
|---|---|---|---|
| `mpaeu` | the published OBIS models, as downloaded | random | all 7 |
| `ogp` | pinned to the published fit points and predictor set | random | leatherback, right whale |
| `ogc` | our own thinning | random | leatherback, right whale |
| `og` | our own thinning | target group: the species' own order | all 7 |
| `ogm` | our own thinning | target group: all air-breathing megafauna | all 7 |
| `ogmp` | pinned to the published fit points | megafauna target group | loggerhead |

## 1. Check an installation against a published model

*`mpaeu_sdm` 0002 and 0006: `OG_HYP_FROM`, `OG_FITOCC_FROM`*

**The problem.** A fit has three random steps before any algorithm runs: the spatial thinning of the records, the
choice among predictor sets ("hypotheses"), and the assignment of cross-validation folds. Run the pipeline twice and
the two models differ, so a difference from the published model says nothing about whether the installation is right.

**The change.** Two optional pins, each pointing at a folder of published species
(`taxonid=<id>/model=mpaeu/`, as on `s3://obis-maps/sdm/species/`):

- `OG_HYP_FROM` reads `best_hypothesis` from the published `log.json` and uses that predictor set, skipping the
  selection step. It stops if the published hypothesis is not one this run would have considered.
- `OG_FITOCC_FROM` reads the published `fitocc.parquet` and uses those presences instead of re-drawing the thinning.

The manifest records both, so a pinned run can always be told from a free one.

**What it showed.** With both pins set, the leatherback fitted on a Mac mini is the published model:

![Leatherback: published model, our pinned re-run, their difference and the cell-by-cell comparison](img/01_control_leatherback.png)

| leatherback, ours / published | cross-validation Boyce | P10 threshold (0 to 100) | cell-by-cell r |
|---|---|---|---|
| Maxent | 0.943 / 0.802 | 40 / 49 | 0.952 |
| random forest | 0.969 / 0.934 | 77 / 77 | 0.991 |
| XGBoost | 0.935 / 0.950 | 48 / 49 | 0.976 |
| ensemble | 0.949 / 0.895 | 51 / 57 | **0.977** |

On the 13 held-back evaluation records the two ensembles score AUC 0.93 / 0.94 and Boyce 0.78 / 0.78. The right
whale, pinned the same way, matches at r = 0.969 (P10 77 / 82); without the pins it drops to r = 0.88, which is the
size of the run-to-run noise the pins remove.

What still differs is instructive. From the same tuning grid the three algorithms picked different winners than the
published run did (Maxent hinge instead of linear + quadratic features; a different `mtry`; XGBoost gamma 0 and 50
rounds instead of gamma 4 and 100). That is what a different random fold assignment does, and it cannot be pinned
because the published run's seed is not recorded. The ensemble absorbs it.

> The 9 November email quoted "Boyce 0.540 vs 0.552" for this comparison. That figure is the mean over every row of
> the ensemble metrics file, including its standard-deviation rows, so it is the same calculation on both sides but
> not a Boyce index anyone should quote. The table above uses the fold means.

## 2. The same species gives the same model, however it is run

*`mpaeu_sdm` 0001 and 0003: seed per species*

**The problem.** The pipeline sets one seed (`set.seed(2023)`) at the top of the script. What a species then draws
depends on where it sits in the species list and on which parallel worker picks it up, so a species fitted alone and
the same species fitted in a batch of thousands are different models, and neither can be re-created later.

**The change.** Each species is seeded with its own AphiaID at the start of `model_species()`, and again for the
bootstrap (AphiaID for the background draw, AphiaID + iteration for each refit). One detail took a second patch:
`furrr` switches a parallel worker's random-number generator to L'Ecuyer-CMRG, and `set.seed()` keeps whatever
generator is current, so the same seed gave different draws alone and in a batch. `.cm_seed()` now names the
generator explicitly (Mersenne-Twister). The seed is written to the manifest.

**What it showed.**

- The right whale, fitted without pins, deleted and fitted again, came back identical (ensemble cell-by-cell r with
  the published model 0.882 both times).
- The leatherback ends with the same count of fit points, 8,227, whether it is run alone (`ogc`) or beside other
  species in parallel (`og`, `ogm`); the right whale with 155 in all three.
- `scripts/og/test_cvpred.R` asserts on synthetic data that the same seed gives identical held-out predictions for
  all three algorithms.

Recording the seed is the one change here we would suggest for the published models too: it is what would have let
us pin the fold assignment in section 1.

## 3. Keep each fold's held-out predictions

*`mpaeu_msdm` 0001 and `mpaeu_sdm` 0001: `cvpred`, `cvpredtrain`*

**The problem.** During tuning each algorithm is fitted on four fifths of the spatial blocks and tested on the fifth.
The pipeline keeps the summary of that test (`cvmetrics.parquet`: AUC, Boyce, TSS per fold) and throws away the
predictions themselves. Any question the summary does not answer then needs a refit: a different metric, a threshold
chosen on held-out data, a map of where the model fails.

**The change.** The three model modules return, for the tuning that was selected, two tables that the pipeline
writes beside the metrics:

| file | holds |
|---|---|
| `..._method=<m>_what=cvpred.parquet` | every row of the fit table once, predicted by the fold-model that did **not** see it |
| `..._method=<m>_what=cvpredtrain.parquet` | the same fold-models' predictions on the rows they **were** trained on |

Columns: `species, method, fold, idx, presence, lon, lat, pred` (`idx` is the row in the fit table, so the three
algorithms line up; `pred` is 0 to 1). No model is fitted twice: the only extra work is predicting each fold-model
on its own training rows. The tables stay out of the model `.rds`, and `options(obissdm.cvpred = FALSE)` switches
the whole thing off.

**The check.** Recomputing the Boyce index from the saved predictions gives the stored metric exactly (leatherback
Maxent: 0.943431739670196 from both), and `scripts/og/test_cvpred.R` asserts that every row is held out exactly
once, that fold and presence agree with the fit table, and that nothing leaks into `cvmetrics`.

**What it showed.** The pipeline's P10 threshold keeps 90 % of the fit points because it is defined on them. Apply
the same rule inside each fold (the threshold from the rows the fold-model was trained on, counted on the block it
never saw) and it keeps 51 to 62 % of the leatherback's presences, 58 % overall:

![Leatherback: held-out presences kept or missed by each fold's P10 threshold, on a map and per fold](img/03_heldout_fold_predictions.png)

This matters for anything that turns a suitability surface into a footprint. In a pilot on 24 species with an IUCN
range, the models' own P10 values (group medians 51 to 77) cut far too much to reproduce the range extents. A threshold set on held-out predictions is one
way to an honest one; ours is `msens::heldout_threshold()`
([range.R](https://github.com/MarineSensitivity/msens/blob/main/R/range.R)), and it needs only these two files.

## 4. Draw the background from a target group

*`mpaeu_sdm` 0003: `OG_BG_FROM`*

**The problem.** The background is a uniform random sample of the cells in the species' masked environmental stack.
Records are not uniform: they cluster where people look. A common remedy is a target-group background, taken from
places where related species were recorded, so background and presences share the same sampling effort. The pipeline
had no way to try it.

**The change.** `OG_BG_FROM` names a Parquet file of locations (`cell_id, lon, lat`), optionally with an `{id}`
placeholder for the AphiaID, or a `.csv` that maps each species to its own file. When it is set:

- the background is drawn from those locations that fall on valid cells of this species' own masked stack (so the
  realm and depth limits still apply), as many as the pipeline would have drawn at random, or all of them if fewer;
- the same pool supplies the absences for the held-back evaluation records, and the background of the bootstrap
  refits, so the three stay consistent;
- `log.json` and the manifest record the type, the file, how many locations were available and how many were asked
  for; a shortfall is noted.

Unset, the background is drawn exactly as before.

**What it showed.** The obvious target group is the wrong one. For a turtle, "turtle records" are mostly the
loggerhead's own records, so presences and background are the same places:

![Cross-validation Boyce and evaluation-record AUC for seven species under four backgrounds](img/02_background_gate_vs_eval.png)

- With the **species' own order** as target group (`og`), every model scored below its megafauna twin on the
  held-back records, and the loggerhead fell below chance (AUC 0.42).
- With **all air-breathing megafauna** (`ogm`: turtles, marine mammals, seabirds) or the **random** default
  (`ogc`), the models sit in the same band as the published ones.
- The left panel is the important one for the pipeline: the gate reads the cross-validation Boyce index, and every
  one of these models passes it comfortably, including the one that is worse than chance. Cross-validation shares
  the bias of the background it is computed against.

For 19,000 species "megafauna" does not generalise, so our plan is the random default. A floor on the metrics of the
held-back evaluation records, beside the cross-validation gate, would have caught the failing model; that is a
suggestion rather than a patch.

## 5. Choose the depth layers

*`mpaeu_sdm` 0003: `OG_HAB_DEPTH`*

**The change.** The pipeline picks surface, water-column-mean or bottom Bio-ORACLE layers from each species' mode of
life. `OG_HAB_DEPTH=depthsurf|depthmean|depthmax` overrides that choice for loading, prediction, post-evaluation and
(through `log.json`) the bootstrap, and writes a line in the log saying what it replaced, for example
`hab_depth overridden by OG_HAB_DEPTH: depthmean (mode_life benthic) -> depthsurf`.

**Why.** We wanted one environmental stack across the seven species, so that a difference between two runs could
only come from the setting under test. All of our runs use the surface layers.

**What it showed, and a question.** The published logs give `depthmean` for five of the six sea turtles (mode of
life "benthic" for the loggerhead, hawksbill and olive ridley, "demersal" for the green and Kemp's ridley) and
`depthsurf` for the leatherback ("pelagic_surface") and the right whale ("pelagic"). So our leatherback and whale
runs use the same layers as the published models, and our other five turtles do not. That is one of two differences
that could explain why the published loggerhead reaches into the Bering Sea and ours does not (section 7 has the
map); we have not yet re-run with `depthmean` to separate them. Are benthic and demersal the intended classes for
the hard-shelled turtles?

## 6. Follow a long fit, and audit it afterwards

*`mpaeu_sdm` 0005: `_what=progress.tsv`; 0001, 0003, 0006: `_what=manifest.json`*

**The problem.** Between the bias metrics and the end of the fit the pipeline writes nothing. Our first loggerhead
fit ran for twelve and a half hours in that silence, and from outside there was no telling a hang from a slow step.

**The change, progress marks.** A small file in the species folder gets one line as each step ends, the record
counts before and after thinning, and a start and an end line for each algorithm. Writing can never stop a fit
(every write is wrapped in `try()`).

```
time                 what                    note
2026-10-08 09:12:33  Thinning                80012 -> 24316 points
2026-10-08 09:24:43  Fit maxent              start
2026-10-09 03:44:07  Fit maxent              done
2026-10-09 03:44:07  Fit rf                  start
2026-10-09 03:50:41  Fit rf                  done
```

**What it showed.** The hours are Maxent tuning, not thinning (our first guess) and not the other two algorithms:

![Wall time of four fits split into Maxent, random forest, XGBoost and the rest](img/04_progress_marks.png)

In our runs fit time is close to a flat 10 minutes plus 3 minutes per 100 fit points, and Maxent is most of it. The
tuning grid is two feature sets by four regularisation values by five folds; the hinge features are the expensive
half. Random forest and XGBoost take 2 to 12 minutes whatever the record count, and random forest's
cross-validation AUC matched or beat Maxent's for 6 of the 7 species in our megafauna runs and 7 of 7 in the
published ones. For the 19,000 species this hardly matters (their median is 80 occupied cells, and our two smallest
species, at 155 fit points, took 11 to 15 minutes), but for the few hundred data-rich species a lighter Maxent grid
or a cap on fit points is the difference between minutes and a day.

**The change, manifest.** `manifest.json` is written beside `log.json` when a species finishes. It holds what is
needed to say exactly what was run: species, seed, start and end, host and cores, R version, the commit of both
repositories and of the installed `obissdm`, the depth layers and predictor set, the background (type, file, sizes),
the algorithms, every option of this page as it was set, and the version of every loaded package.

One limit to know: the commit is read when the manifest is written, at the end of the run, while the functions were
loaded at its start. A commit made to the clone while a run is alive is therefore recorded for a run that did not
use it. Do not commit to the branch during a run (or record the commit at start; an easy change if this goes
upstream).

## 7. Run it on one machine

*`mpaeu_sdm` 0001, 0002, 0004 and `mpaeu_msdm` 0002*

These are the changes without which the pipeline does not run outside OBIS's cluster. None alters a model.

- **Cores and algorithms from the environment.** `n_cores` was fixed at 40 for the fit and 80 for the bootstrap; it
  is now `OG_CORES` (default 8). `OG_ALGOS` limits the algorithms, for smoke tests only.
- **Results folder, not the clone.** The resume ledgers (`storr`) were created in the working directory; they now
  live with the outputs. The bootstrap script took its acronym and results folder from fixed values
  (`/data/scps/v5/results`); they come from `OG_ACRO` and `OG_OUT`, and `OG_SPECIES` limits it to a subset.
- **Current period only, unless asked.** The fit and the bootstrap predict the current period;
  `OG_SCENARIOS=all` restores the full set of 11 (current plus five SSPs at two decades). For a species with few
  records the scenarios are most of a published run:

  ![Minutes per step in the published log and in our current-only re-run, for the right whale and the leatherback](img/05_scenarios_time.png)

- **Cleaning up one run leaves the others.** A failed or restarted species deleted the whole `taxonid=<id>/` folder.
  With a single `model=mpaeu` per species that is harmless; as soon as a second acronym shares the output root, a
  restart of one run deleted every other run of that species. It now deletes `taxonid=<id>/model=<acro>/` only.
- **`progressr` off by default** (`OG_PROGRESS=1` turns it on). In a sequential, single-species run a `sink()`
  inside the fit knocks its output sink out of step, and the run died with "current sink index (0) is out of sync"
  after the model had finished.
- **`polars` is no longer loaded.** It is only used to read a species dataset stored as one Parquet file, not the
  `key=*.parquet` folder layout used here, and it is a heavy dependency for one unused code path.
- **`plot.sdm_respcur()` with current `dplyr`.** `tapply()` returns a one-dimensional list array that
  `dplyr::bind_rows()` now rejects; `split()` + `lapply()` gives the same result and works.

Our driver is `scripts/og/run_og.R`: it sets the species, the acronym and the output folder and then sources the
pipeline's own `codes/model_fit.R` or `codes/post_bootstrap.R`.

### What the pins isolated: the loggerhead's thinning

The loggerhead is the one species where our maps and the published one disagree, and `OG_FITOCC_FROM` is what let us
say why. The thinning distance comes from a spatial-autocorrelation test on a random sample of 1,000 records, and
above 15,000 records the pipeline switches to a grid-based prune. The published run kept 1,160 fit points of 80,012
records; ours, on a different draw, kept 23,666. Same background, same tuning, same layers, two sets of fit points:

![Loggerhead footprint at P10: published, ours pinned to the published 1,160 fit points, ours with 23,666 fit points](img/06_loggerhead_fit_points.png)

| 0.05 degree cells at or above P10 | published | `ogmp`: 1,160 points | `ogm`: 23,666 points |
|---|---|---|---|
| US Alaska | 55,807 | 0 | 0 |
| US Atlantic | 51,436 | 32,532 | 32,626 |
| US Gulf | 23,874 | 17,439 | 11,450 |
| US Pacific | 61,327 | 198,141 | 55,943 |
| whole globe | 3,594,664 | 7,280,016 | 2,723,519 |
| fit time | 6 h 41 (OBIS's machine) | 1 h 30 | 19 h 21 |

Fewer fit points give a looser model that paints more than twice as much of the globe and three times as much of the
US Pacific; more fit points cost a day of Maxent. Neither of ours reaches Alaska, where the published model has 55,807 cells; the published run differs from
ours in background and in depth layers (section 5), and we have not separated the two. A fixed cap on fit points, or
a fixed thinning distance, would make the outcome independent of the draw.

## What changes when nothing is set

With an empty environment the patched pipeline fits the same models with the same settings as upstream, except:

- one species at a time is seeded with its AphiaID (upstream: one seed for the whole list);
- only the current period is predicted (`OG_SCENARIOS=all` for all 11);
- 8 cores (`OG_CORES`), and `progressr` off (`OG_PROGRESS=1`);
- the ledgers are created in the results folder;
- three kinds of extra file appear per species: `cvpred` / `cvpredtrain` per algorithm, `manifest.json`,
  `progress.tsv`;
- cleaning up removes only this acronym's folder.

## What could go upstream

In the order we would send them, smallest and least arguable first. Each can be reshaped to OBIS's conventions, for
example as entries in `sdm_conf.yml` rather than environment variables, and renamed away from the `OG_` prefix.

1. `plot.sdm_respcur()` fix (`mpaeu_msdm` 0002): a bug fix, three lines.
2. Clean only the run's own folder (`mpaeu_sdm` 0004): a fix.
3. Cores, paths and scenarios as settings, `progressr` and `polars` (parts of `mpaeu_sdm` 0001 and 0002).
4. Seed per species, with the generator named, recorded in the log (parts of 0001 and 0003).
5. Held-out fold predictions (`mpaeu_msdm` 0001 and the writer in `mpaeu_sdm` 0001).
6. Manifest and progress marks (0001, 0005, 0006), with the commit read at the start of the run.
7. Target-group background and depth-layer override as options (0003).
8. The two pins (0002), as a testing tool: "does my installation reproduce a published model?"

Findings that are not patches, for discussion:

- **Acceptance gate.** A floor on the held-back evaluation metrics beside the cross-validation Boyce index
  (section 4).
- **Thinning.** A cap on fit points or a fixed distance, so that 80,012 records cannot become 1,160 or 23,666 fit
  points depending on a random sample (section 7).
- **Thresholds.** P10 on the training predictions is strict out of sample (section 3), which matters wherever a
  surface becomes a footprint.
- **Maxent tuning.** The hinge half of the grid is most of the cost of a data-rich species (section 6).
- **Depth layers for sea turtles** (section 5).
- **Resume ledger.** The pipeline skips a species its ledger calls finished and still exits 0, even when the outputs
  have been removed. We wrap each fit in a check that lives outside the pipeline (`scripts/og/ledger.R`).

## Apply, check, re-export

`base.tsv` records, per repository, the upstream commit the series starts from and the tree hash of the patched head.

```sh
scripts/og/patches.sh apply     # base.tsv + patches -> branch msens-patches (clones the repository if it is missing)
scripts/og/patches.sh check     # the same in throwaway clones; stops if a tree differs from base.tsv
scripts/og/patches.sh export    # clones -> patches + base.tsv; run after every commit on msens-patches
```

`apply` and `check` compare tree hashes because commit ids differ between machines and trees do not. Re-export after
every commit on `msens-patches`, and commit the result with the run it belongs to. `export` deletes and rewrites the
two repository folders, so this README and `img/` live beside them, not inside.

The figures are drawn by `scripts/og/patches_figures.R` from `data/og/cv_metrics.csv`, `data/og/timings.csv`, the
run folders under `~/_big/sdm/og/` and OBIS's published models (a local copy, or the public bucket when there is
none):

```sh
Rscript scripts/og/patches_figures.R          # all six, into scripts/og/patches/img/
Rscript scripts/og/patches_figures.R 2 4      # only figures 2 and 4
```
