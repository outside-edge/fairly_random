source("R/recode.R")
included <- readRDS("data/derived/matches.rds")
missing <- subset(readRDS("data/derived/exclusions.rds"), status == "missing toss")
fields <- c("id", "date", "type_of_match", "win_game", "archive")
x <- rbind(included[fields], missing[fields])
raw <- read.csv("data/raw/matches.csv.gz")
raw$id <- scorecard_id(raw$url)
i <- match(x$id, raw$id)
x$missing <- x$id %in% missing$id
x$year <- as.integer(substr(x$date, 1, 4))
x$team1 <- raw$team1[i]
x$team2 <- raw$team2[i]
x$ground <- raw$ground[i]
records <- readRDS("data/raw/toss_records.rds")
restored <- records$id[records$status == "restore"]
stopifnot(!anyDuplicated(x$id), !anyNA(i), !anyNA(x$win_game), x$type_of_match == raw$type_of_match[i],
          x$win_game == raw$win_game[i], all(restored %in% included$id),
          x$missing == (is.na(raw$win_toss[i]) & !x$id %in% restored),
          sum(x$missing) == 1187, sum(x$missing & x$win_game != 0) == 973)

profile <- function(data, groups, limit = Inf) {
  results <- lapply(groups, function(index) {
    rows <- data[index, ]
    stopifnot(!anyNA(index), nrow(rows) > 0)
    c(Total = nrow(rows), Missing = sum(rows$missing), Decisive = sum(rows$missing & rows$win_game != 0),
      Rate = sprintf("%.2f%%", 100 * mean(rows$missing)))
  })
  tab <- as.data.frame(do.call(rbind, results))
  if (is.finite(limit)) tab <- head(tab[order(-as.integer(tab$Missing), rownames(tab)), ], limit)
  knitr::kable(tab, format = "pipe", row.names = TRUE, align = "rrrr")
}
by_group <- function(data, group, limit = Inf) {
  stopifnot(!anyNA(group), length(group) == nrow(data))
  sets <- split(seq_len(nrow(data)), group)
  profile(data, sets, limit)
}
teams <- function(data, limit) {
  by_group(rbind(data, data), c(data$team1, data$team2), limit)
}
era <- cut(x$year, c(1772, 1821, 1850, 1900, 1950, 1980, 1990, 2000, 2010, 2020),
           labels = c("1773–1821", "1822–1850", "1851–1900", "1901–1950", "1951–1980",
                      "1981–1990", "1991–2000", "2001–2010", "2011–2020"))
states <- c("New South Wales", "Queensland", "South Australia", "Tasmania", "Victoria", "Western Australia")
australia <- with(x, year %in% 1977:1986 & team1 %in% states & team2 %in% states & type_of_match == "First-class")
clusters <- list(
  "Lord's grounds through 1900" = x$year <= 1900 & startsWith(x$ground, "Lord's"),
  "Lord's grounds, 1829–1900" = x$year %in% 1829:1900 & startsWith(x$ground, "Lord's"),
  "Australian state pairs, 1977–86" = australia,
  "Youth ODIs, Jan 11–Feb 1, 1998" = x$type_of_match == "Youth ODI" & x$date >= "1998-01-11" & x$date <= "1998-02-01",
  "India v West Indies women, 1976 Tests" = x$type_of_match == "Women's Test" & x$year == 1976 &
    x$team1 == "India Women" & x$team2 == "West Indies Women"
)
# An unknown toss can add or subtract one net win only if the match was decisive.
bounds <- function(start) {
  known <- included$margin[included$year >= start]
  unknown <- x[x$missing & x$year >= start, ]
  n <- length(known) + nrow(unknown)
  d <- sum(unknown$win_game != 0)
  limits <- 100 * (sum(known) + c(-d, d)) / n
  data.frame(Start = start, Retained = length(known), Net = sum(known), Missing = nrow(unknown),
             Decisive = d, Observed = 100 * mean(known), Low = limits[1], High = limits[2])
}
ranges <- do.call(rbind, lapply(c(min(x$year), min(included$year), 1901), bounds))
stopifnot(ranges$Net == c(649, 649, 601), ranges$Decisive == c(973, 647, 310))
writeLines(c(
  "# Where are the missing tosses?", "",
  "Each match is either retained or excluded solely for a missing winner. Other exclusions",
  "including invalid winner IDs are outside these denominators. Rates refer to this extract,",
  "not all cricket played. Decisive counts missing games with a match winner. Only those",
  "can change net wins. Draws and ties still change the denominator.", "",
  "## By corrected start year", "", by_group(x, era), "",
  "## How much can the blanks change the win gap?", "",
  "Start with the full extract, then the first year with any observed toss, then the 20th century.",
  "Observed is the retained gap in percentage points. For Low and High, assume every missing game",
  "had a toss. Subtract or add all decisive missing games to net wins and divide by all games",
  "in that window. These are extreme assignments, not confidence intervals. Restricting years",
  "changes which games we study. [Early rules](validation.md#early-innings-choices) also varied.", "",
  knitr::kable(ranges, format = "pipe", digits = 2, row.names = FALSE), "",
  "## By original format label", "", by_group(x, x$type_of_match), "",
  "## Search clusters", "", profile(x, clusters), "",
  "The second Lord's row is a subset of the first. Start with the 1829 code and check",
  "[MCC scorebooks](https://www.lords.org/mcc/heritage-collections/what-we-do) for explicit tosses.",
  "These are fixture filters. The Australian rows require two state teams in a first-class game.",
  "The youth window covers the 1998 Under-19 World Cup. Check the competition on each card.", "",
  "## Teams with the most missing records", "",
  "Each game counts for both sides. Names follow the source, so England in an early",
  "first-class fixture does not imply a Test. Do not sum the team rows.", "",
  "### Through 1900", "", teams(subset(x, year <= 1900), 8), "",
  "### Since 1901", "", teams(subset(x, year > 1900), 12), "",
  "### Australian state pairs, 1977–86", "", teams(x[australia, ], 6), "",
  "Generated by [the audit script](../scripts/04_missing_audit.R) during `make exhibits`."
), "docs/missing.md")
