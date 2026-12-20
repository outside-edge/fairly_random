# Fairly Random: The Effect of Winning the Toss on Winning the Match

Apoorva Lal, Derek Willis, Gaurav Sood, and Avidit Acharya

[Working draft](ms/cricket_paper.pdf) · [Analysis audit](docs/audit.md) · [Missing tosses](docs/missing.md) · [Data](data/README.md)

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

Toss winners won 14,552 of 36,752 matches and lost 13,901. Their advantage
was **1.77 percentage points** (95% interval 0.87 to 2.67). The adjusted
estimate was 1.73 points. Captains chose to field in matches accounting for
643 of 651 net wins. Conditions may explain both the choice and the outcome.

We combine both evening labels before analysis. In ODIs and T20s the
advantage was 3.40 points in day/night matches and −0.15 in day matches.
The difference was 3.56 points (−0.11 to 7.22).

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

| Path | Contents |
|---|---|
| [Reconciliation](data/README.md#revised-sample) | Source decisions and coverage |
| [Recode](scripts/01_recode.R) and [rules](R/recode.R) | One match per scorecard, corrected dates, ratings and schedule |
| [Balance checks](R/balance.R) and [results](tabs/balance.tex) | Four checks on assignment |
| [Analysis](scripts/02_results_revised.R) | [Estimates](tabs/outcomes.tex), [contrasts](figs/contrasts.pdf) and [additional groups](tabs/groups.tex) |
| [Paper inputs](scripts/03_paper_revised.R) | Adjusted estimates and [generated manuscript values](tabs/results.tex) |
| [Historical audit](scripts/01_audit.R) | Benchmarks in `data/derived/audit.rds` |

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

- [External validation](docs/validation.md) compares the revised sample
  with the full Cricsheet archive and checks individual scorecards.

- `make replication` rebuilds both alternate CSVs with the dplyr script and
  checks every winner against the source. This uses the locked dplyr, readr, lubridate
  and broom. The alternate sample uses a different snapshot from the paper.
- `make sources` runs the [sister-repository comparison](data/README.md#sister-repositories)
  with jsonlite and local copies of the upstream files.

The original [submission](ms/fin_submission/cricket.pdf) is preserved for comparison.
