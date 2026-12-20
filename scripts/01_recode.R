source("R/audit.R")
source("R/recode.R")
dir.create("data/derived", showWarnings = FALSE)
raw <- read.csv("data/raw/matches.csv.gz")
new <- read.csv("data/final_output.csv")
raw$id <- scorecard_id(raw$url)
raw$archive <- sample_flow(raw)
toss <- reconcile_toss(raw, readRDS("data/raw/toss_records.rds"))
raw <- toss$matches
dates <- reconcile_dates(raw, new, read.csv("data/raw/date_evidence.csv"))
raw$date <- dates$date
saveRDS(toss$review, "data/derived/toss_review.rds")
saveRDS(dates$review, "data/derived/date_review.rds")
raw$status <- classify_matches(raw, read.csv("data/raw/county_tosses.csv"))
print(table(raw$archive, raw$status))
excluded <- raw[
  raw$status != "included",
  c("id", "date", "type_of_match", "archive", "status", "url", "win_game")
]
saveRDS(excluded, "data/derived/exclusions.rds")
x <- raw[raw$status == "included", ]
print(table(x$type_of_match, x$day_n_night))
stopifnot(
  x$bat_or_bowl %in% 1:2,
  !anyNA(as.Date(x$date)),
  max(x$date) <= "2020-06-30"
)
ratings <- rbind(
  read.csv("data/rankings_test.csv"),
  read.csv("data/rankings_odi.csv")
)
x <- prepare_matches(x, read.csv("data/grounds.csv"), ratings)
saveRDS(x, "data/derived/matches.rds")
