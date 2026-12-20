# What the toss data support

This audit describes the [archived draft](../ms/fin_submission/cricket.tex).
The [working draft](../ms/cricket_paper.pdf) uses the
[revised sample](../data/README.md#revised-sample). The historical estimate
is 1.80 percentage points (0.89 to 2.72). The revised estimate is 1.78
(0.88 to 2.68).

## 1. Which matches count as day/night?

The archived analysis pools both evening labels. We retain that definition
in the upstream recode. The original limited-overs comparison is 117 net wins
in 3,556 day/night matches versus −25 in 11,223 day matches. The difference
is 3.51 points (−0.23 to 7.26). Including matches labeled women's T20 and removing
the toss announcement gives 3.56 points (−0.11 to 7.22). These comparisons
mix competitions and venues. The labels cannot establish a start time or a
causal effect of moving a match to daylight.

## 2. Reconstructing the sample

[The earlier CSV](../data/README.md) matches the saved team records.
The later CSV shares 35,322 scorecard URLs. Toss and game winner IDs agree
on all shared games, yet 9,303 decisions change from bat to field and 4,462
format labels are empty. In the 2,040 overlapping Cricsheet ODIs, toss
winners and decisions agree with the earlier file in every case. The later
file disagrees on 762 decisions. For example, in the [2019 World Cup final](https://www.ecb.co.uk/matches/100381)
New Zealand chose to bat. The earlier row for 1144530 says 1, the later row 2.
This comparison covers part of the ODI sample. Other formats need separate checks.

| Exclusive stage | Removed | Remaining |
|---|---:|---:|
| Historical rows | | 56,328 |
| Other formats, including 1,421 labeled Women's T20, 16,792 List A and 30 T10 | 18,243 | 38,085 |
| Missing or zero choice | 1,024 | 37,061 |
| No result | 426 | 36,635 |
| Missing toss winner | 1,272 | 35,363 |
| Abandoned | 3 | 35,360 |
| Toss winner matches neither team | 3 | 35,357 |

The last three have a choice recorded. The draft misses the 1,272 entirely,
including 1,100 first-class matches. Of the 1,272, 1,023 have a winner.
If all had a toss and we added just this group, the extreme assignments
give (638 ± 1,023) / 36,629, or **−1.05 to +4.53 points**. These are bounds,
not predictions or a confidence interval. Recover the toss records and
distinguish genuine no-toss rules from missing data. In contrast, counting
all 429 additional in-format games with a valid toss and no winner as zero
gives 1.78 points. This changes the question to winning per recorded toss.

The analysis includes 1,524 explicitly flagged youth games. Excluding those
gives 1.84 points. Domestic labels can still mask age groups. The sample
ranges from recorded years 1822 to 2020, with substantial gaps. Avoid “census”
until coverage is checked against competition schedules.

## 3. What Tables 2 and 3 measure

The treatment is winning the right to choose. Both sides play the same
match. Give the toss winner +1 for a win, −1 for a loss and 0 otherwise.
The average is (13,871 − 13,233) / 35,357. Both sides getting half credit
or both getting zero in a draw produces the same within-match difference.
It changes the levels. Batting and fielding first have raw win rates of
13,272 / 35,357 = **37.54%** and 13,832 / 35,357 = **39.12%**.
The draft's 49.2% and 50.8% include half credit.

Of 8,253 neutral scores, 8,055 are draws, 197 are ties and one is a toss
announcement (595129). Among ties, 89 mention a winner. Decide whether to
count regulation or eventual results. Excluding the announcement gives
1.805 points. [Prep lines 368–376](../scripts/01_prep.R#L368) treat any
unrecognized double zero as half a win each. Require an explicit outcome class.

For each match the two team rows have opposite assignments. All 35,357
pairs reconcile with the raw file. The standard error is the sample standard
deviation of match differences divided by the square root of the match count.
For disjoint groups we add their estimated variances. This treats matches
as independent. The match-clustered regression agrees (0.466 points).
With independent fair coins and no effect on either team's outcome or sample
inclusion, the 27,104 decisive games give a two-sided exact binomial
p-value of 0.000109. Leaving out each recorded year in turn gives 1.58 to
2.06 points. Neither calculation resolves selective recording.

Adding team, format and period controls successively gives 1.801, 1.799
and 1.800 points. Table 2 rounds correctly. The results text says 1.7.
The tests row in Figure 2 gives 130 / 2,782 = **4.67 points** (1.69 to 7.66),
consistent with the body, versus 4.9 in the abstract. Excluding 266 youth
Tests gives 5.21. Men's Tests alone give 5.37. The gap between all Tests and
first-class games is 2.34 (−0.86 to 5.53), so the ranking is uncertain.

The 94% calculation is 599 / 638 net wins from matches where the toss winner
chose to field. The other 39 came from matches where the winner chose to bat.
Captains see the conditions before deciding. The groups can differ even if
changing a given captain's decision would never help. Keep the accounting
and drop the causal attribution. The three instrumental-variable estimates
reproduce at 13.91, 13.38 and 13.38 points. The draft rightly cautions that
when both captains prefer to field, winning makes batting first less likely.
The ratio cannot then be read as the effect of batting first for a single
group induced to bat by winning the toss.

## 4. Balance and subgroup checks

| Claim | Audit and consequence |
|---|---|
| Home team | 3,240 / 6,377 reproduces. Country equals team name excludes all flagged women's and youth teams from being coded home. It measures a name match. |
| Previous toss | [Results lines 21–22](../scripts/02_results.R#L21) lag descending rows before sorting. A one-row lag gives 17,174 / 34,293 versus 17,189 / 34,283 in Table 1. Only 27,680 matches contribute. Both teams qualify in 6,613, making their outcomes dependent. Resolve dates, team identities and same-day games, then simulate whole toss sequences and recompute the lag in each draw. |
| Underdog | 2,001 / 4,054 counts 80 equal-rating games twice and requires unrelated venue data. With distinct positive ratings and no venue restriction, 1,921 / 3,895 (two-sided p = .405). |
| Umpires | 2,075 / 4,044 reproduces. Of these, 2,422 are after 1992, including 370 Tests. The code counts a TV umpire and treats missing nationalities as zero matches. The historical cutoff does not describe this measure. Table 1 uses two-sided tests despite one-sided prose. |
| Rating gap | Only 4,033 matches have paired ratings. The code uses ≤15 versus >15, includes zero ratings here, and assigns 119 games at 15 to the lower group. Large minus small gaps give −1.03 points in Tests (−10.10 to 8.03) and +1.10 in ODIs (−6.26 to 8.47). The abstract claims similarity beyond this precision. ODI batting shares are 51.9% for large and 54.6% for small gaps, reversed in prose. Confirm ratings precede play. |
| Duckworth–Lewis | 160 wins, 168 losses and 5 ties give −2.40 points (−13.08 to 8.27). The difference from other ODIs is −2.87 (−13.83 to 8.09). Actual target revision occurs after the toss. This subset cannot establish fairness to the chasing side or captains' forecasting ability. |
| Time and place | 199 dates differ between snapshots, 176 even after the year adjustment. Match 356498 moves from 2020 to 1920. The T20 time series omits 1,924 T20 internationals included in the pooled T20 estimate. Geography omits 299 matches. The Asian batting share is 51.0%, versus 50.1% in prose. The England panel excludes 28 March games. Month alone cannot identify a weather mechanism. |

## 5. Repairs and remaining limits

The production path now starts with [01_recode.R](../scripts/01_recode.R).
It bypasses the historical preparation script's inconsistent paths and
reads the source snapshot directly. The working draft uses generated tables
and revised checks. The older scripts and tables preserve the historical
comparison. The [data notes](../data/README.md) document each exclusion,
the alternate replication repair and source limitations.

The original alternate file gave both teams identical scores in all 32,768
games, including 13,112 double wins. The corrected exports have zero double
wins. [Tests](../tests/replication.R) compare both teams against the raw
winner across all 55,993 alternate scorecards. This error did not affect
the archived paper's main estimate.

We cannot certify coverage, establish every missing assignment, or verify
when each rating was released. The ratings analysis uses the prior calendar
month as a safeguard. Subgroup estimates are exploratory.
