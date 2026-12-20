# External checks on the toss data

We matched 5,993 of the paper's 36,788 games (16.3%) to the
[Cricsheet all-match archive](https://cricsheet.org/downloads/all_json.zip)
downloaded December 19, 2026. Agreement is strongest evidence for the
covered competitions. It tells us little about the oldest first-class
records. Different websites can draw on the same underlying scorecards.

## What matched

We joined on scorecard number and checked both team names in either order.
We removed the women's suffix for this comparison and mapped four New
Zealand team nicknames and World-XI to their equivalents. The
[script](../scripts/06_validate_cricsheet.py) lists each mapping.
We compared the outcome at the end of regulation, distinguishing draws
from ties and ignoring tiebreakers. We compared the Duckworth–Lewis flag
against the external outcome method, without inferring whether it rained.

| Paper format | Retained | Shared |
|---|---:|---:|
| Test | 2,784 | 666 |
| Other first-class | 17,877 | 775 |
| ODI | 6,532 | 2,041 |
| T20 | 9,595 | 2,511 |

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

## Sheffield Shield scorecards

The separate `toss_records` review matched 140 Sheffield Shield fixtures
by both teams and result. Start dates agree for 138. We checked the explicit toss and
decision against innings order. All 62 comparison fixtures agreed with
the original assignments and choices. The other 78 are new assignments
from the 1,272 originally missing. None of those 1,272 matched Cricsheet,
so the Cricsheet overlap is unchanged.

For example, [ss910](https://www.cricketarchive.com/Queensland/Scorecards/37/37588.html)
names Queensland as choosing to bat against Victoria on November 4, 1977.
In [ss912](https://cricketarchive.com/Archive/Scorecards/37/37605.html),
New South Wales chose to field against South Australia on November 11.
CricketArchive may require a subscription. The [receipt guide](../data/README.md#missing-winners)
explains how to see the extracted evidence without live access.

The recovered matches contribute 20 wins, 24 losses and 34 draws for toss
winners. The estimate moves from 653 / 36,710 to 649 / 36,788. Queensland
played in 58 of the 78 games. The search favored digitized competitions
and does not establish how much the toss mattered in games still missing.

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

## Additional scorecards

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
[receipt guide](../data/README.md#missing-winners) for the record-level
decisions. In the historical search all 21 readable cards checked from
the [Lord's index](https://cricketarchive.com/Archive/Grounds/11/596_f.html)
marked the toss unknown. This does not establish what the original
scorebooks contain.

## Early innings choices

[Missingness by era, format and team](missing.md) shows that every match
through 1821 lacks a winner of the toss in our extract. The
[1774 laws](https://archive.acscricket.com/research/Laws_of_Cricket/1774.html)
and [1809 code](https://archive.acscricket.com/research/Laws_of_Cricket/1809.html)
gave a visiting side the choice of innings and specified a toss at a third
venue. [Law 38 in 1829](https://archive.acscricket.com/research/Laws_of_Cricket/1829.html)
specified a toss in all matches. These editions do not establish a single
transition date or how any fixture was played. Check whether a toss occurred
before assigning a winner. Do not infer one from venue or innings order.

## Scorecards checked directly

For the 1976 women's Tests in India, [CricketArchive wt52](https://www.cricketarchive.com/Archive/Scorecards/36/36625.html)
reports West Indies Women chose to bat in Bangalore. The [older ESPN card](https://i.imgci.com/db/ARCHIVE/1970S/1976-77/OTHERS%2BICC/WI-WOMEN_IN_IND/WI-WOMEN_IND-WOMEN_WT1_31OCT-02NOV1976.html)
leaves the toss unknown. The first innings agrees. This draw increases the
denominator by one and leaves net wins unchanged.

For the 2019 World Cup semifinals, the ICC reports confirm
[New Zealand chose to bat against India](https://www.icc-cricket.com/tournaments/cricketworldcup/news/rain-stalls-new-zealand-momentum-in-manchester)
and [Australia chose to bat against England](https://www.icc-cricket.com/tournaments/cricketworldcup/news/england-secure-seat-in-cwc19-final-with-resounding-e).
These are checks on particular assignments, not a random sample.

## Why the missing winners remain difficult

We checked all 1,272 original missing cases against the full ZIP, including
the nonnumeric filenames. None matched by ID or by exact start date and
the same pair of normalized team names. An alternative date or team name
can defeat that second check. The ZIP contains 23,646 matches and explicitly
withholds some competitions. Of the 1,272 cases, 1,100 are first-class and
595 predate 1850.

The two historical side_order exports contain all 1,272 rows. Both
supply the same one winner as the later paper export. The old toss_up
export puts team 2 in all 1,261 shared rows with no choice. The
[historical parser](https://github.com/outside-edge/python-espncricinfo/blob/4f3bde830786f16a12ae379588336a7835610bfa/espncricinfo/match.py)
could produce exactly that pattern when no team ID was supplied.
The get_cricket_data HTML export leaves all 1,253 uniquely matched
winners empty. The [data notes](../data/README.md#missing-winners)
describe the remaining evidence.

We also queried the corrected client directly. The
[PCB scorecard](https://www.pcb.com.pk/match_detail.php?match_id=7326)
and the live client agree Sri Lanka Women won the toss and batted in
67505. The old fallback would give Pakistan Women the toss and the
choice to field. The innings order is identical under either account.

The live client returned no winner for 66889, 220410, 220492, 220507,
322543, 329619, 535006 and 1145793. This was a targeted check, not a
live rescrape of every game. For 220410 the
[archived Lord's scorecard](https://i.imgci.com/db/ARCHIVE/1970S/1970/R-O-W_IN_ENG/R-O-W_ENG_17-22JUN1970.html)
names England XI and shows it batting first. [CricketArchive](https://cricketarchive.com/Archive/Scorecards/30/30939.html)
calls the toss unknown. We flag the archival lead for corroboration.
Including it as an England toss loss would give 648 net wins over
36,789 matches, or 1.76 points. Neither this choice nor the New Zealand
disagreement drives the overall result.

## Reproduce

From the project root with Python 3.11 or later and R 4.6.0, run

```sh
make restore
make revised
python3 scripts/06_validate_cricsheet.py /path/to/all_json.zip
```

The download changes. The SHA-256 of the checked ZIP was
`525475c3570c8b9905dbd215d6cc15bd51307ef0497b0af5e7fe5942c28c8ff2`.
The comparison prints the digest and conflicting rows. It never writes
to the paper's dataset or fetches live data during a manuscript build.
