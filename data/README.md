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
`win_game` means no winner recorded. See the [audit](#historical-audit)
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

The later CSV shares 35,322 URLs with the historical sample. Winner IDs
agree, but 9,303 choices change from bat to field and 4,462 format labels
are empty. In 2,040 shared ODIs Cricsheet agrees with every earlier choice
and disagrees with 762 later choices. In the [2019 World Cup final](https://www.ecb.co.uk/matches/100381)
New Zealand chose to bat. For 1144530 the earlier row says 1 and the later row says 2.

## Sister repositories

Keep the historical archive for coverage. Use the Cricsheet records in
[player_value](https://github.com/outside-edge/player_value) to verify and
extend international matches. Use [side_order](https://github.com/outside-edge/side_order)
for dates and historical ratings, taking the last rating available before
the match. Its current build has no toss field. Its older match file has
the same pattern of decision conflicts as the later CSV in this repository.

Run `make sources` with sibling checkouts at the paths in
[the comparison script](../scripts/checks/compare_sources.R). The local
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
from that checkout run `Rscript scripts/sources/import_tosses.R ../toss_records`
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
- The [Shield review](#sheffield-shield-scorecards)
  restores 78 explicitly documented choices. The original decision field
  changes for 34 of them because the original parser had assumed team two.
- The [additional scorecard review](#additional-scorecards)
  restores 12 women’s ODIs, three first-class matches and a T20 warm-up.
- All 23 [youth candidates](raw/toss_candidates.csv) say the batting side
  won and chose to bat. That pattern is compatible with a default. Keep
  these separate until independently confirmed.
- One more has a [single archival report](#disputed-assignment).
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

`Rscript scripts/sources/source_evidence.R` refreshes the date and toss evidence
from Git history and the sibling repositories above. The PCB candidates are
a manual review with a link per row. To refresh the county extract, run
`python3 scripts/sources/county_tosses.py /path/to/cch_json.zip` on the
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

## Historical audit

The [submitted paper](../ms/fin_submission/cricket.pdf) selected 35,357
games from 56,328. In order it excluded 18,243 other formats, 1,024 missing
or zero choices, 426 no results, 1,272 missing toss winners, three abandoned
games and three invalid winners. Toss winners had 13,871 wins and 13,233 losses.
The other 8,253 records included 8,055 draws, 197 ties and one toss announcement
(595129). The 638 net wins give 1.80 percentage points. Of those, 599 came
from matches in which the toss winner fielded. This breakdown cannot identify
the effect of choosing to field.

Run `make models` on the saved team rows. The unadjusted estimate and the
three estimates adding team, format and period controls round to 0.018,
as in the [working table](../tabs/historical/reduced_form_table.tex).
[Submitted Table 2](../tabs/fin_submission/reduced_form_table.tex) reports
0.017 for the three adjusted columns. The saved sample gives 0.018010,
0.017992 and 0.017996. Rounding cannot account for the difference.
The source of the discrepancy remains unknown.

The old previous-toss test used file order and counted both sides in
6,613 games. The revised test orders by corrected date, excludes ambiguous
predecessors and simulates the full sequence of tosses. The old underdog
test counted 80 equal-rating pairs twice and required venue information.
The revised test requires distinct positive ratings from the prior month.
We cannot verify the release date of every rating.

The original alternate analysis assigned both sides identical scores in
32,768 matches, including 13,112 double wins. It did not supply the submitted
regression sample. [The replication test](../tests/replication.R) checks both
sides against the recorded winner across all 55,993 alternate scorecards.

## External validation

We matched 5,993 of the paper's 36,788 games (16.3%) to the
[Cricsheet all-match archive](https://cricsheet.org/downloads/all_json.zip)
downloaded December 19, 2026. Agreement is strongest evidence for the
covered competitions. It tells us little about the oldest first-class
records. Different websites can draw on the same underlying scorecards.

We joined on scorecard number and checked both team names in either order.
We removed the women's suffix for this comparison and mapped four New
Zealand team nicknames and World-XI to their equivalents. The
[script](../scripts/checks/validate_cricsheet.py) lists each mapping.
We compared the outcome at the end of regulation, distinguishing draws
from ties and ignoring tiebreakers. We compared the Duckworth–Lewis flag
against the external outcome method, without inferring whether it rained.

Both teams and all 5,993 match results agree, including 464 draws or ties.
All target adjustment flags agree. No shared match has an uncontested
choice flag. We used the same provider to identify County Championship
awards during preparation, so the 250 retained games from that check
are a repeat check. The other 5,743 matches extend beyond that county check.

Two fixtures disagree on at least one field.

- **1197594, Northern Districts versus Canterbury.** Cricsheet says
  Canterbury chose to field. [New Zealand Cricket](https://archive.nzc.nz/Scorecards/1117/1117220.html)
  and the current ESPN record say Northern Districts chose to bat.
  Both versions put Northern Districts in first. Inferring the toss
  from innings order cannot resolve the conflict. We retain the host
  board's account. Reversing the toss would take the overall surplus
  from 649 to 647 wins. The estimate would move from 1.764 to 1.759 percentage points.
- **1157691, Belize versus Canada.** Cricsheet records September 19,
  2018. The [ESPN record](https://www.espncricinfo.com/ci/engine/match/1157691.html)
  still gives September 20. Both have Belize batting by choice and Canada
  winning by ten wickets. We retain the ESPN date pending stronger evidence.
  This does not establish which date is correct.

Cricsheet labels 238 T20 and 17 first-class fixtures as games between
national teams even though the paper's source labels them outside the
Test, ODI and T20I categories. We now label that comparison by source
format. It cannot separate all national teams from clubs.

Coverage was 666 of 2,784 Tests, 775 of 17,877 other first-class matches,
2,041 of 6,532 ODIs and 2,511 of 9,595 T20s. None of the original 1,272 blanks
matched by ID or exact date and normalized team pair in the 23,646-game ZIP.
A changed date or spelling can defeat the second check.

### Reproduce the comparison

From the project root with Python 3.11 or later and R 4.6.0, run

```sh
make restore
make revised
python3 scripts/checks/validate_cricsheet.py /path/to/all_json.zip
```

The download changes. The SHA-256 of the checked ZIP was
`525475c3570c8b9905dbd215d6cc15bd51307ef0497b0af5e7fe5942c28c8ff2`.
The comparison prints the digest and conflicting rows. It never writes
to the paper's dataset or fetches live data during a manuscript build.

### Sheffield Shield scorecards

The 140 matched fixtures include 62 controls that agree on both winner and
choice. The 78 recoveries add 20 toss-winner wins, 24 losses and 34 draws.
Queensland played in 58. The digitized games may differ from those still missing.

Two draws have conflicting dates. We use the archive's explicit toss
and retain the ESPN date in each case. Matching the fixtures does not
resolve which start date is correct.

- Perth starts on [March 7, 1981 in ESPN](https://i.imgci.com/db/ARCHIVE/1980S/1980-81/AUS_LOCAL/SS/WA_QLD_SS_07-10MAR1981.html)
  and [March 6 in ss1008](https://cricketarchive.com/Queensland/Scorecards/40/40992.html).
  Both name McConnell and Weser as umpires and show Shipperd run out for
  140 in Western Australia's 305 for eight declared. Queensland chose to field.
- Brisbane starts on [December 17, 1981 in ESPN](https://i.imgci.com/db/ARCHIVE/1980S/1981-82/AUS_LOCAL/SS/QLD_SOA_SS_17-20DEC1981.html)
  and [December 18 in ss1018](https://www.cricketarchive.com/Queensland/Scorecards/41/41868.html).
  Both name Philippe and Taylor as umpires and show Wessels caught by
  Wright off Winter for 23 in the first innings. Queensland chose to bat.

### Additional scorecards

A further 16 assignments add eight wins, seven losses and one draw for
toss winners. Twelve are women's ODIs, including five of six fixtures at
the [1999 European Championship](https://www.cricketarchive.com/CricketIreland/Events/Womens_European_Championship_1999.html).
For example, [Denmark chose to field](https://www.cricketarchive.com/CricketIreland/Scorecards/68/68123.html)
and lost by 42 runs. The four others are [Surrey](https://www.cricketarchive.com/Surrey/Scorecards/36/36932.html),
[Nottinghamshire](https://www.cricketarchive.com/Nottinghamshire/Scorecards/33/33458.html),
[Pakistan International Airlines](https://www.pcb.com.pk/quaideazam-trophy-200708/match/21770.html)
and a [New Zealand warm-up](https://archive.nzc.nz/Scorecards/245/245724.html).
The PCB reports the airline chose to field. The suspected batting-first
default in the youth data cannot explain that entry.

The [1998 youth tournament index](https://archive.nzc.nz/Events/MTN_Under-19s_World_Cup_1997-98.html)
lists 50 matches in our comparison. Among 33 missing, 30 cards explicitly
mark the toss unknown and three were inaccessible. Of 17 already recorded,
13 readable cards agree on winner and choice. For instance, the
[PCB](https://www.pcb.com.pk/mtn-under19s-world-cup-199798/match/7394.html)
reports New Zealand chose to bat against Sri Lanka, while
[NZC](https://archive.nzc.nz/Scorecards/65/65264.html) leaves it unknown.
An unknown entry cannot establish that the PCB is wrong.

We held two [Denmark matches](https://en.wikipedia.org/wiki/Netherlands_women%27s_cricket_team_against_Denmark_in_Germany_in_1998)
pending scorecard confirmation and two PCB warm-ups that report the
batting side chose to bat without corroboration. See the
[receipt guide](#missing-winners) for the record-level
decisions. In the historical search all 21 readable cards checked from
the [Lord's index](https://cricketarchive.com/Archive/Grounds/11/596_f.html)
marked the toss unknown. This does not establish what the original
scorebooks contain.

## Early innings choices

[Missingness by era, format and team](../tabs/missing.md) shows that every match
through 1821 lacks a winner of the toss in our extract. The
[1774 laws](https://archive.acscricket.com/research/Laws_of_Cricket/1774.html)
and [1809 code](https://archive.acscricket.com/research/Laws_of_Cricket/1809.html)
gave a visiting side the choice of innings and specified a toss at a third
venue. [Law 38 in 1829](https://archive.acscricket.com/research/Laws_of_Cricket/1829.html)
specified a toss in all matches. These editions do not establish a single
transition date or how any fixture was played. Check whether a toss occurred
before assigning a winner. Do not infer one from venue or innings order.

### Disputed assignment

The live client returned no winner for 66889, 220410, 220492, 220507,
322543, 329619, 535006 and 1145793. This was a targeted check, not a
live rescrape of every game. For 220410 the
[archived Lord's scorecard](https://i.imgci.com/db/ARCHIVE/1970S/1970/R-O-W_IN_ENG/R-O-W_ENG_17-22JUN1970.html)
names England XI and shows it batting first. [CricketArchive](https://cricketarchive.com/Archive/Scorecards/30/30939.html)
calls the toss unknown. We flag the archival lead for corroboration.
Including it as an England toss loss would give 648 net wins over
36,789 matches, or 1.76 points. Neither this choice nor the New Zealand
disagreement drives the overall result.
