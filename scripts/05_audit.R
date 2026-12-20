source("R/recode.R")
source("R/audit.R")
raw <- read.csv("data/raw/matches.csv.gz")
flow <- sample_flow(raw)
print(table(flow))
stopifnot(
  !anyDuplicated(raw$url),
  sum(flow == "missing toss") == 1272,
  sum(flow == "no result") == 426,
  sum(flow == "missing choice") == 1024
)
print(table(flow, grepl("won", raw$outcome)))
m <- raw[flow == "included", ]
d <- match_margin(m)
x <- as.data.frame(readRDS("data/regression_sample.rds"))
check_pairs(x, m)
w <- x[x$wintoss == 1, ]
w <- w[match(m$url, w$url), ]
stopifnot(w$wingame * 2 - 1 == d, w$match_id == m$match_id)
new <- read.csv("data/final_output.csv")
stopifnot(!anyDuplicated(new$url))
other <- new[match(m$url, new$url), ]
print(with(
  other,
  c(
    absent = sum(is.na(url)),
    changed_choice = sum(bat_or_bowl != m$bat_or_bowl, na.rm = TRUE),
    changed_date = sum(date != m$date, na.rm = TRUE),
    blank_format = sum(type_of_match == "", na.rm = TRUE)
  )
))
shared <- !is.na(other$url)
stopifnot(
  other$win_toss[shared] == m$win_toss[shared],
  other$win_game[shared] == m$win_game[shared]
)
print(table(m$bat_or_bowl, other$bat_or_bowl, useNA = "ifany"))
print(m[
  m$win_game == 0 & !grepl("drawn|tied", m$outcome),
  c("match_id", "outcome")
])

rated <- !is.na(w$diff_ranks)
large <- rated & w$diff_ranks > 15
audit <- archive_estimates(m, w, d, rated, large)
saveRDS(audit, "data/derived/audit.rds")
print(round(audit$estimates, 3))
print(round(audit$contrasts, 3))
print(archive_balance(x))
bat <- m$bat_or_bowl == 1
print(binom.test(sum(d == 1), sum(d != 0))$p.value)
print(range(tapply(seq_along(d), w$year, function(i) mean(d[-i]) * 100)))
print(table(x$bat_first, x$wingame))
print(table(w$res_match_exists, w$draw))
print(table(w$type_of_match, w$youth))
print(table(w$year != as.integer(substr(other$date, 1, 4)), useNA = "ifany"))
for (group in list(
  w$continent,
  w$time_unit,
  ifelse(w$country == "England", w$month, NA),
  ifelse(rated, paste(w$type_of_match, large), NA)
)) {
  print(aggregate(
    cbind(margin = d, chose_bat = bat),
    list(group = group),
    mean
  ))
}

# Sensitivity to missing assignments, conditional on those games having a toss.
missing <- raw[flow == "missing toss", ]
decided <- sum(missing$win_game != 0)
print(100 * (sum(d) + c(-decided, decided)) / (length(d) + nrow(missing)))
valid <- with(raw, win_toss == team1_id | win_toss == team2_id)
print(100 * sum(d) / sum(valid & flow != "other format", na.rm = TRUE))
print(table(m$type_of_match, grepl("tied.*won", m$outcome)))
print(table(x$home_country, x$women, x$youth))
