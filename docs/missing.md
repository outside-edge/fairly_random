# Where are the missing tosses?

Each match is either retained or excluded solely for a missing winner. Other exclusions
including invalid winner IDs are outside these denominators. Rates refer to this extract,
not all cricket played. Decisive counts missing games with a match winner. Only those
can change net wins. Draws and ties still change the denominator.

## By corrected start year

|          | Total| Missing| Decisive|    Rate|
|:---------|-----:|-------:|--------:|-------:|
|1773–1821 |   331|     331|      326| 100.00%|
|1822–1850 |   500|     280|      256|  56.00%|
|1851–1900 |   582|      89|       81|  15.29%|
|1901–1950 |  1522|      40|       20|   2.63%|
|1951–1980 |  2252|     225|      116|   9.99%|
|1981–1990 |  1979|     100|       53|   5.05%|
|1991–2000 |  2912|      58|       57|   1.99%|
|2001–2010 | 10294|      27|       27|   0.26%|
|2011–2020 | 17603|      53|       52|   0.30%|

## How much can the blanks change the win gap?

Start with the full extract, then the first year with any observed toss, then the 20th century.
Observed is the retained gap in percentage points. For Low and High, assume every missing game
had a toss. Subtract or add all decisive missing games to net wins and divide by all games
in that window. These are extreme assignments, not confidence intervals. Restricting years
changes which games we study. [Early rules](validation.md#early-innings-choices) also varied.

| Start| Retained| Net| Missing| Decisive| Observed|   Low| High|
|-----:|--------:|---:|-------:|--------:|--------:|-----:|----:|
|  1773|    36772| 648|    1203|      988|     1.76| -0.90| 4.31|
|  1822|    36772| 648|     872|      662|     1.76| -0.04| 3.48|
|  1901|    36059| 600|     503|      325|     1.66|  0.75| 2.53|

## By original format label

|             | Total| Missing| Decisive|  Rate|
|:------------|-----:|-------:|--------:|-----:|
|First-class  | 18897|    1023|      826| 5.41%|
|ODI          |  4130|       0|        0| 0.00%|
|T20I         |  1049|       0|        0| 0.00%|
|Test         |  2382|       0|        0| 0.00%|
|Twenty20     |  6402|      68|       68| 1.06%|
|Women's ODI  |  1160|      16|       16| 1.38%|
|Women's T20  |  1346|      10|        9| 0.74%|
|Women's T20I |   863|       0|        0| 0.00%|
|Women's Test |   140|       4|        1| 2.86%|
|Youth ODI    |  1309|      63|       63| 4.81%|
|Youth T20I   |    12|       0|        0| 0.00%|
|Youth Test   |   285|      19|        5| 6.67%|

## Search clusters

|                                      | Total| Missing| Decisive|   Rate|
|:-------------------------------------|-----:|-------:|--------:|------:|
|Lord's grounds through 1900           |   479|     343|      330| 71.61%|
|Lord's grounds, 1829–1900             |   287|     152|      144| 52.96%|
|Australian state pairs, 1977–86       |   274|     104|       59| 37.96%|
|Youth ODIs, Jan 11–Feb 1, 1998        |    50|      33|       33| 66.00%|
|India v West Indies women, 1976 Tests |     6|       4|        1| 66.67%|

The second Lord's row is a subset of the first. Start with the 1829 code and check
[MCC scorebooks](https://www.lords.org/mcc/heritage-collections/what-we-do) for explicit tosses.
These are fixture filters. The Australian rows require two state teams in a first-class game.
The youth window covers the 1998 Under-19 World Cup. Check the competition on each card.

## Teams with the most missing records

Each game counts for both sides. Names follow the source, so England in an early
first-class fixture does not imply a Test. Do not sum the team rows.

### Through 1900

|                        | Total| Missing| Decisive|   Rate|
|:-----------------------|-----:|-------:|--------:|------:|
|Marylebone Cricket Club |   325|     199|      181| 61.23%|
|England                 |   285|     175|      173| 61.40%|
|Hampshire XI            |   121|     114|      110| 94.21%|
|Kent XI                 |    99|      81|       77| 81.82%|
|Surrey XI               |    76|      75|       74| 98.68%|
|Cambridge University    |   126|      64|       61| 50.79%|
|Oxford University       |    83|      48|       39| 57.83%|
|Sussex XI               |    58|      41|       38| 70.69%|

### Since 1901

|                         | Total| Missing| Decisive|   Rate|
|:------------------------|-----:|-------:|--------:|------:|
|South Australia          |   862|      46|       30|  5.34%|
|Victoria                 |   874|      46|       24|  5.26%|
|New South Wales          |   889|      44|       25|  4.95%|
|Western Australia        |   672|      44|       25|  6.55%|
|West Indians             |   266|      36|       15| 13.53%|
|Indians                  |   186|      32|       10| 17.20%|
|Tasmania                 |   446|      28|       14|  6.28%|
|Australians              |   355|      23|        8|  6.48%|
|Surrey                   |   564|      23|       12|  4.08%|
|England Young Cricketers |    83|      22|       12| 26.51%|
|Australia Under-19s      |   266|      20|       18|  7.52%|
|Marylebone Cricket Club  |   207|      20|        9|  9.66%|

### Australian state pairs, 1977–86

|                  | Total| Missing| Decisive|   Rate|
|:-----------------|-----:|-------:|--------:|------:|
|Victoria          |    94|      46|       24| 48.94%|
|South Australia   |    94|      45|       29| 47.87%|
|New South Wales   |    97|      44|       25| 45.36%|
|Western Australia |    97|      44|       25| 45.36%|
|Tasmania          |    69|      27|       14| 39.13%|
|Queensland        |    97|       2|        1|  2.06%|

Generated by [the audit script](../scripts/04_missing_audit.R) during `make exhibits`.
