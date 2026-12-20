# Data for the toss audit

The source snapshot for the September 2023 submission is [raw/matches.csv.gz](raw/matches.csv.gz).
It contains 56,328 ESPNCricinfo rows. This is a compressed copy of an earlier
repository file. We identified it by reconstructing the sample and matching
team IDs, toss assignments, decisions and outcomes for both sides of all
35,357 included games. This verifies agreement with the saved analysis.
It does not establish that the scraper covered every match.

To compare the underlying bytes in a checkout with history, run

```sh
git show c882716:data/final_output.csv | shasum -a 256
gzip -dc data/raw/matches.csv.gz | shasum -a 256
```

Both return `e03b2232b499f127acb66be19228f5555facaee1da4f02fb54c422534d842240`.

Use the scorecard URL as the join key. Two older rows share ID 881723.
The Barbados XI game points to 851511 and the Thailand Women game to 881723.
The historical codes for batting and fielding are 1 and 2. A zero in
`win_game` means no winner recorded. See the [audit](../docs/audit.md)
before interpreting those rows.

| File | Role |
|---|---|
| `final_output.csv` | Later snapshot from 0561f79. Compare dates and decisions before using this file. |
| `matches_long.csv`, `regression_sample.rds` | Historical team rows and final analysis sample. The audit checks the RDS against raw results and uses its rating, location, time and umpire fields. |
| `grounds.csv`, `rankings_*.csv` | Venue and monthly ICC rating lookups in the old preparation script. |
| `match_all_rep.csv`, `dropped_matches_rep.csv`, `elo/` | Alternate replication from the later snapshot. Both team scores have been checked against the recorded winner. |
| `data_process.ipynb`, `json/` | Historical collection code and match lists. The audit runs offline from the archived CSV. |

## Independent comparison

Download the [Cricsheet ODI JSON archive](https://cricsheet.org/downloads/odis_json.zip)
and run `make benchmark ODIS=/path/to/odis_json.zip` with jsonlite installed.
The download changes. The archive checked here had SHA-256
`13fd90cfc06b0dcbc2127c0b7619503d75f746e55eb3dbce12e3157b2e525709`.
The script matches scorecard numbers, checks dates and removes the suffix
“ Women” from team names for comparison. It prints separate decision tables
for the two snapshots. The overlap excludes games absent from either file.

## Sister repositories

Keep the historical archive for coverage. Use the Cricsheet records in
[player_value](https://github.com/outside-edge/player_value) to verify and
extend international matches. Use [side_order](https://github.com/outside-edge/side_order)
for dates and historical ratings, taking the last rating available before
the match. Its current build has no toss field. Its older match file has
the same pattern of decision conflicts as the later CSV in this repository.

Run `make sources` with sibling checkouts at the paths in
[the comparison script](../scripts/05_compare_sources.R). The local
player_value checkout is named `war`. Its raw Cricsheet files must be present.
The T20I model build starts in 2021, so the comparison reads raw JSON.
These counts describe local snapshots and can change as inputs are updated.

| Source | Shared records checked | Result |
|---|---:|---|
| toss_up, 1f974cb | 27,892 decisions | All agree |
| get_cricket_data, bec551e | 26,281 decisions | All agree after excluding repeated IDs and missing choices |
| side_order, 1bae72d, historical cricket_matches.csv | 35,323 decisions | 9,304 differ |
| side_order, current build | 7,529 dates | All agree |
| player_value, e7aa877, Cricsheet | 2,041 ODIs, 666 Tests, 1,280 T20Is | All decisions and dates agree. The only two toss-winner name differences are World-XI versus ICC World XI (1117821 and 1117824). |

The 9,304 differences in the older side_order file are a separate comparison
from the 9,303 in this repository's later CSV. The ESPN-based files share
source material, so agreement alone cannot establish accuracy.

None of the three Cricsheet archives covers any of the 1,272 missing
assignments. For 1,261 of them, toss_up lists team 2 every time and leaves
the choice blank. The [2016 parser](https://github.com/outside-edge/python-espncricinfo/blob/bef228a7e4cb8d4a26278407fd83ebfbfc632fb1/espncricinfo/match.py)
returned team 2 whenever the winner ID failed to match team 1. Treat these
as unresolved until scorecards establish who actually won the toss.

## Alternate replication

The original score calculation compared both teams with team 1's ID.
The repair preserves all 32,768 retained and 23,225 excluded matches.
Each file uses one row per match. Across both files there are 55,993
distinct URLs and match IDs. Match 62387 now scores Australia 1 and
South Africa 0. Match 62413 scores Australia 0 and England 1.

The alternate script preserves its original scoring convention. Draws
receive half credit, ties and other records without a winner receive zero
for both teams. A missing or invalid toss ID leaves the toss-dependent
indicators missing. The three zero toss IDs in the excluded file are now
missing in that export. The raw source is unchanged. These files still
carry the later snapshot's recording and coverage limitations.

## Revised sample

Run `make revised`. The [recode](../scripts/01_recode.R) writes one row per
scorecard to `data/derived/matches.rds` and a row for each omission to
`data/derived/exclusions.rds`. The [rules](../R/recode.R) assign
each match one reason in order of priority. We exclude List A and T10,
uncontested awards, no results and unplayed games including walkovers,
unknown outcomes, invalid winner IDs and missing toss winners. We keep
draws and regulation ties even when a tiebreaker follows. The historical
choice filter is unnecessary. Every eligible match has a known choice.

Starting from 35,357 matches we remove 595129, whose result only says
Mpumalanga Under-15s won the toss and elected to field. We add 1,336
matches labeled women's T20 missed by the old label filter and restore 96
assignments, including 78 Sheffield Shield games. This gives 36,788. The common sample of 35,356 has
a 1.80 point advantage, compared with 1.76 overall. We retain explicit youth
matches. We pool `night match` with `day/night match` in `lighting` and
preserve `day_n_night` for provenance.

### Missing winners

The frozen [receipt file](raw/toss_records.rds) comes from the sibling
`toss_records` repository at commit `da66bb2`. Its 1,334 records cover
all 1,272 original omissions and 62 known comparison matches. To refresh
from that checkout run `Rscript scripts/00_import_tosses.R ../toss_records`
and inspect the changes before rebuilding. To read a receipt in R, use

```r
cards <- readRDS("data/raw/toss_records.rds")
jsonlite::prettify(cards$receipt[cards$id == 357251])
```

Each receipt preserves the review date, a link to the source, the original
row fields, any candidate evidence and the reason for the disposition.
The paper joins by scorecard number and verifies the URL, teams, original
date and result before applying the separately reviewed date corrections.
Only records marked `restore` supply new assignments.

The review in `data/derived/toss_review.rds` covers each original omission by
scorecard. The [collection notebook](data_process.ipynb) saved the raw
winner ID alongside a derived decision. The [2020 parser](https://github.com/outside-edge/python-espncricinfo/blob/4f3bde830786f16a12ae379588336a7835610bfa/espncricinfo/match.py)
could default to team 2 and infer the decision from the first innings.
This explains how a decision can coexist with a missing winner. It cannot
tell us why the original scorecard lacked a winner. The HTML extract has
1,253 blank winners and 19 absent rows. Of the 1,272, 1,100 are first-class
games and 595 precede 1850.

- [67505](https://www.pcb.com.pk/match_detail.php?match_id=7326) has a
  later winner ID and a PCB scorecard naming Sri Lanka Women. Replace the
  missing winner and change field to bat.
- [67452](https://www.cricketarchive.com/Archive/Scorecards/36/36625.html)
  records West Indies Women choosing to bat in Bangalore. The game was drawn.
- The [Shield review](../docs/validation.md#sheffield-shield-scorecards)
  restores 78 explicitly documented choices. The original decision field
  changes for 34 of them because the original parser had assumed team two.
- The [additional scorecard review](../docs/validation.md#additional-scorecards)
  restores 12 women’s ODIs, three first-class matches and a T20 warm-up.
- All 23 [youth candidates](raw/toss_candidates.csv) say the batting side
  won and chose to bat. That pattern is compatible with a default. Keep
  these separate until independently confirmed.
- One more has a [single archival report](../docs/validation.md).
  Two 2009 warm-ups have unconfirmed PCB batting-first claims and two
  1998 Denmark matches have only a secondary account.
  Another 1,137 have only the team 2 fallback and 11 lack even that.
  All 1,176 unresolved cases remain excluded. One additional missing
  winner formerly failed the choice filter and 10 came from women's T20s.
  This explains the revised 1,187.

### Dates

The date log in `data/derived/date_review.rds` records 514 discrepancies.
[Issue 9](https://github.com/outside-edge/fairly_random/issues/9) flags
two-digit years. Between f7350b0 and the August 2020 snapshot, 306 dates
moved back a century. The 2021 export fixes 206 more first-class dates,
retaining month and day. Of these, 199 were in the archived analysis and
seven lacked toss winners. Its year adjustment had caught 23 of the 199.
The pattern fits ambiguous centuries. The precise conversion step is unknown.

For 205 of the 206, toss_up agrees with the later date. For example,
356498 moves from December 24, 2020 to December 24, 1920. For 1221891
the earlier cross-check is absent. Use December 16, 1920 from the later
export because December 2020 postdates collection. Two further disagreements
require individual evidence. Keep February 12, 1955 for
[62785](https://www.pcb.com.pk/india-in-pakistan-195455/match/210.html)
and use June 28, 1986 for
[67017](https://i.imgci.com/link_to_database/ARCHIVE/1980S/1986/OTHERS%2BICC/IND-WOMEN_IN_ENG/IND-WOMEN_ENG-WOMEN_WODI2_28JUN1986.html).
No blanket century adjustment applies.

### Source refresh and checks

`Rscript scripts/00_source_evidence.R` refreshes the date and toss evidence
from Git history and the sibling repositories above. The PCB candidates are
a manual review with a link per row. To refresh the county extract, run
`python3 scripts/county_tosses.py /path/to/cch_json.zip` on the
[Cricsheet County Championship archive](https://cricsheet.org/downloads/cch_json.zip)
(SHA-256 `bf97e9720c6ad84c2082131dec0fb8e9ec2408544e400e3b61227e5cb67b3e0a`).
All 471 records join on ID, teams and date. Cricsheet marks 221 as
[uncontested](https://cricsheet.org/format/json/#toss). These were already
lost to the historical choice filter. All 250 contested decisions and
winners agree. This check only covers 2016–2019 in that competition.

The four [balance tests](../R/balance.R) use a single comparison per match.
The home check uses the source's designation. The umpire check requires
both on-field countries to match one side in a Test, ODI or T20I after removing
women's and youth suffixes. Prior games follow corrected start dates within
team IDs. We omit ambiguous same-day sequences and require exactly one
prior winner. We repeat that selection in 4,999 simulated schedules.
The other tests are two-sided exact binomial tests. We report Holm-adjusted
probabilities across the four tests.

We use paired positive ratings in the preceding calendar month for 969
men's Tests and 2,566 men's ODIs. This avoids using a rating updated by
the match itself, assuming month labels are accurate. The 72 ties have no
underdog. All 86 differences of exactly 15 points count as close. We never
require a mapped venue to compare ratings.
