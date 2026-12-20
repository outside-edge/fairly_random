source("R/recode.R")
source("R/audit.R")
raw <- read.csv("data/raw/matches.csv.gz")
flow <- sample_flow(raw)
print(table(flow))
stopifnot(!anyDuplicated(raw$url), sum(flow == "missing toss") == 1272,
          sum(flow == "no result") == 426, sum(flow == "missing choice") == 1024)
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
print(with(other, c(absent = sum(is.na(url)), changed_choice = sum(bat_or_bowl != m$bat_or_bowl, na.rm = TRUE),
                    changed_date = sum(date != m$date, na.rm = TRUE),
                    blank_format = sum(type_of_match == "", na.rm = TRUE))))
shared <- !is.na(other$url)
stopifnot(other$win_toss[shared] == m$win_toss[shared], other$win_game[shared] == m$win_game[shared])
print(table(m$bat_or_bowl, other$bat_or_bowl, useNA = "ifany"))
print(m[m$win_game == 0 & !grepl("drawn|tied", m$outcome), c("match_id", "outcome")])

lighting <- recode_lighting(m$day_n_night)
stopifnot(lighting == w$day_n_night)
odi <- grepl("ODI", m$type_of_match)
t20i <- grepl("T20I", m$type_of_match)
intl <- odi | t20i
limited <- intl | m$type_of_match == "Twenty20"
test <- grepl("Test", m$type_of_match)
day <- lighting == "day match"
dl <- m$duckworth_lewis == 1
rated <- !is.na(w$diff_ranks)
large <- rated & w$diff_ranks > 15
small <- rated & !large
bat <- m$bat_or_bowl == 1
adult <- !grepl("Youth", m$type_of_match)
groups <- list(all = rep(TRUE, nrow(m)), Tests = test, senior_Tests = test & adult,
               men_Tests = m$type_of_match == "Test", first_class = m$type_of_match == "First-class",
               ODI = odi, T20I = t20i, T20_domestic = limited & !intl,
               day = limited & day, day_night = limited & !day,
               international_day = intl & day, international_pooled = intl & !day,
               ODI_day = odi & day, ODI_pooled = odi & !day,
               T20I_day = t20i & day, T20I_pooled = t20i & !day,
               DL = odi & dl, no_DL = odi & !dl, bat = bat, field = !bat,
               rated_close = small, rated_far = large, no_youth_flag = adult,
               known_outcome = grepl("drawn|tied", m$outcome) | m$win_game != 0)
results <- intervals(lapply(groups, function(g) estimate(d[g])))
results$bat_pct <- vapply(groups, function(g) 100 * mean(bat[g]), numeric(1))
print(round(results, 3))
comparisons <- list(pooled_day = contrast(limited & !day, limited & day),
                    intl_pooled_day = contrast(intl & !day, intl & day),
                    ODI_pooled_day = contrast(odi & !day, odi & day),
                    T20I_pooled_day = contrast(t20i & !day, t20i & day),
                    DL_other = contrast(odi & dl, odi & !dl),
                    Test_FC = contrast(test, m$type_of_match == "First-class"),
                    Test_gap = contrast(test & large, test & small),
                    ODI_gap = contrast(odi & large, odi & small))
gaps <- intervals(lapply(comparisons, function(f) f(d)))
print(round(gaps, 3))
print(binom.test(sum(d == 1), sum(d != 0))$p.value)
print(range(tapply(seq_along(d), w$year, function(i) mean(d[-i]) * 100)))
saveRDS(list(estimates = results, contrasts = gaps), "data/derived/audit.rds")

# Recreate the lag on the saved file order before any sorting.
previous_row <- ave(x$wintoss, x$name, FUN = function(v) c(NA, head(v, -1)))
eligible <- !is.na(x$home_country)
lower <- x$rank == ave(x$rank, x$mid, FUN = min) & x$rank > 0
ump <- with(x, !is.na(umpire1) & !is.na(umpire2) & di_type_of_match == "International" & umpire >= 2)
balance <- list(home = x$home_country, lag_as_stored = eligible & previous_row == 1,
                underdog_as_stored = lower & eligible, strict_underdog = lower & x$diff_ranks > 0,
                umpire = ump, umpire_after_1992 = ump & x$year > 1992)
print(t(vapply(balance, function(g) {
  z <- x[which(g), ]
  c(wins = sum(z$wintoss), rows = nrow(z), matches = length(unique(z$mid)))
}, numeric(3))))
print(table(x$bat_first, x$wingame))
print(table(w$res_match_exists, w$draw))
print(table(w$type_of_match, w$youth))
print(table(w$year != as.integer(substr(other$date, 1, 4)), useNA = "ifany"))
for (group in list(w$continent, w$time_unit, ifelse(w$country == "England", w$month, NA),
                   ifelse(rated, paste(w$type_of_match, large), NA))) {
  print(aggregate(cbind(margin = d, chose_bat = bat), list(group = group), mean))
}

# Sensitivity to missing assignments, conditional on those games having a toss.
missing <- raw[flow == "missing toss", ]
decided <- sum(missing$win_game != 0)
print(100 * (sum(d) + c(-decided, decided)) / (length(d) + nrow(missing)))
valid <- with(raw, win_toss == team1_id | win_toss == team2_id)
print(100 * sum(d) / sum(valid & flow != "other format", na.rm = TRUE))
print(table(m$type_of_match, grepl("tied.*won", m$outcome)))
print(table(x$home_country, x$women, x$youth))
