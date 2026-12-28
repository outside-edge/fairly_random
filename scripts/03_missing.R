source("R/missing.R")
source("R/recode.R")
included <- readRDS("data/derived/matches.rds")
excluded <- readRDS("data/derived/exclusions.rds")
missing <- subset(excluded, status == "missing toss")
raw <- read.csv("data/raw/matches.csv.gz")
records <- readRDS("data/raw/toss_records.rds")
x <- missing_sample(included, missing, raw, records)
stopifnot(sum(x$missing) == 1187, sum(x$missing & x$win_game != 0) == 973)
ranges <- do.call(
  rbind,
  lapply(
    c(min(x$year), min(included$year), 1901),
    missing_bounds,
    included = included,
    x = x
  )
)
stopifnot(ranges$Net == c(649, 649, 601), ranges$Decisive == c(973, 647, 310))
dir.create("tabs", showWarnings = FALSE)
writeLines(missing_report(x, ranges), "tabs/missing.md")
history <- assignment_history(included, excluded)
write.csv(history, "tabs/assignment_history.csv", row.names = FALSE)
