# Fairly Random: The Effect of Winning the Toss on Winning the Match

Apoorva Lal, Derek Willis, Gaurav Sood, and Avidit Acharya

[Working draft](ms/cricket_paper.pdf) · [Analysis audit](data/README.md#historical-audit) · [Missing tosses](tabs/missing.md) · [Data](data/README.md)

## Question and motivation

How much does winning the toss help a cricket team win the match? The winner
chooses whether to bat or field first. The toss gives us a way to measure the
value of having that choice. Captains choose how to use it, so the same
comparison cannot tell us what would happen if we made them bat first.

## Data and research design

Each match contributes one comparison between the toss winner and the other
team. A win counts as +1, a loss as −1, and a game with no recorded winner
as zero. The average measures the gap in win rates. A causal interpretation
requires a fair toss and a sample whose inclusion preserves that comparison.

## Findings

Toss winners won 14,564 of 36,788 matches and lost 13,915. Their advantage
was **1.76 percentage points** (95% interval 0.87 to 2.66). The adjusted
estimate was 1.72 points. Captains chose to field in matches accounting for
644 of 649 net wins. Conditions may explain both the choice and the outcome.

We combine both evening labels before analysis. In ODIs and T20s the
advantage was 3.43 points in day/night matches and −0.15 in day matches.
The difference was 3.58 points (−0.08 to 7.25).

## Reproduce the paper and audit

Use R 4.6.0 from the repository root. The project profile loads renv.
Run `make restore` once to install the versions in `renv.lock`. The first
restore needs network access. The paper build uses the archived inputs
and runs without live scorecard requests.

```sh
make restore
make check
```

Use `make check` to build the paper, lint the R code, and run the
analysis and historical tests. `make ci-docker` runs the base R tests
in Rocker. `make paper` rebuilds just the revised analysis and manuscript.
It requires fixest, knitr, kableExtra, ggplot2, scales, latexmk, pdfLaTeX
and BibTeX. Linting uses lintr.

The analysis saves full-precision R objects in `data/derived/`. Use
`readRDS("data/derived/results.rds")` to inspect the estimates. The
[rendering helpers](R/paper.R) generate booktabs tables and a
[comparison plot](figs/contrasts.png) from those same estimates.
`make analysis` regenerates the exhibits and audit without compiling LaTeX.

Run from the repository root. The numbered scripts execute in order.
They read and write files. The [R functions](R/) take their inputs as arguments.

| Stage | What it produces |
|---|---|
| [01 Recode](scripts/01_recode.R) | One row per retained match, [source decisions](data/README.md#revised-sample), exclusions and evidence logs |
| [02 Estimate](scripts/02_estimate.R) | Win gaps, subgroup comparisons and [balance checks](R/balance.R) |
| [03 Profile missing tosses](scripts/03_missing.R) | [Coverage by era, format and team, with bounds](tabs/missing.md) |
| [04 Build exhibits](scripts/04_exhibits.R) | Adjusted models, [tables and manuscript values](tabs/) and [figures](figs/) |
| [05 Audit](scripts/05_audit.R) | Historical estimates in `data/derived/audit.rds` and checks against the submitted sample |

`make revised` runs 01–02. `make exhibits` runs 01–04. `make analysis` runs all five.
[Source refreshes](scripts/sources/) require external inputs. [Independent checks](scripts/checks/)
use separate snapshots. Keep [historical scripts](scripts/historical/) out of the build.
They can overwrite the original regression sample. The folders named
`historical` in `tabs/` and `figs/` preserve earlier working exhibits.
The `fin_submission` folders preserve the exhibits the submitted paper used.

The [manuscript workflow](https://github.com/outside-edge/fairly_random/actions/workflows/manuscript.yml)
runs on pushes to master, pull requests, and manual dispatch. It restores
R packages, runs `make check`, and uploads the freshly compiled PDF from
`ms/build/`. The workflow cannot commit changes. To update dependencies,
edit `DESCRIPTION`, install the packages in the project library, run
`renv::snapshot()`, and review the lockfile diff.

## Scorecard evidence

The [receipt guide](data/README.md#missing-winners) explains how to inspect
each original assignment, its sources and the review decision. The analysis
reads a frozen copy from the separate `toss_records` project. No sibling
checkout or live website is required to compile the paper.

## Independent checks

- [External validation](data/README.md#external-validation) compares the revised sample
  with the full Cricsheet archive and checks individual scorecards.

- `make replication` rebuilds both alternate CSVs with the dplyr script and
  checks every winner against the source. This uses the locked dplyr, readr, lubridate
  and broom. The alternate sample uses a different snapshot from the paper.
- `make sources` runs the [sister-repository comparison](data/README.md#sister-repositories)
  with jsonlite and local copies of the upstream files.

The original [submission](ms/fin_submission/cricket.pdf) is preserved for comparison.
