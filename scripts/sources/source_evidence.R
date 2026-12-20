# Optional refresh from the local historical checkouts. The extracts are committed.
source("R/audit.R")
a <- read.csv("data/raw/matches.csv.gz")
a$id <- as.integer(sub("[.]html$", "", basename(a$url)))
a$flow <- sample_flow(a)
late <- read.csv("data/final_output.csv")
prior <- read.csv(pipe("git show f7350b0:data/final_output.csv"))
toss <- read.csv("../toss_up/data/final_output.csv")
html <- read.csv(
  "../get_cricket_data/data/final_output.csv",
  strip.white = TRUE
)
stopifnot(
  !anyDuplicated(a$id),
  !anyDuplicated(late$url),
  !anyDuplicated(toss$match_id),
  identical(prior$url, a$url)
)
ti <- match(a$id, toss$match_id)
gi <- match(a$id, html$match_id)
ni <- match(a$url, late$url)
differs <- function(x, reference) !is.na(x) & x != reference
dates <- data.frame(
  id = a$id,
  june_2020 = prior$date,
  august_2020 = a$date,
  august_2021 = late$date[ni],
  toss_up = toss$date[ti],
  html = html$date[gi]
)
changed <- differs(prior$date, a$date) |
  differs(dates$august_2021, a$date) |
  differs(dates$toss_up, a$date)
write.csv(dates[changed, ], "data/raw/date_evidence.csv", row.names = FALSE)
missing <- a$flow == "missing toss"
stopifnot(!any(a$id[missing] %in% html$match_id[duplicated(html$match_id)]))
tosses <- data.frame(
  id = a$id,
  toss_up = toss$win_toss[ti],
  choice = toss$bat_or_bowl[ti],
  html = html$win_toss[gi],
  later = late$win_toss[ni]
)
write.csv(tosses[missing, ], "data/raw/toss_evidence.csv", row.names = FALSE)
