# Reproduce the submission's selection in a mutually exclusive order.
sample_flow <- function(raw) {
  with(raw, {
    reason <- rep("included", nrow(raw))
    reason[!(win_toss == team1_id | win_toss == team2_id)] <- "invalid toss"
    reason[grepl("abandoned|cancelled|walkover", outcome)] <- "abandoned"
    reason[is.na(win_toss)] <- "missing toss"
    reason[grepl("No result", outcome)] <- "no result"
    reason[!bat_or_bowl %in% 1:2] <- "missing choice"
    reason[
      !grepl("Test|First-class|ODI|T20I|Twenty20", type_of_match)
    ] <- "other format"
    reason
  })
}

match_margin <- function(matches) {
  stopifnot(nrow(matches) > 0, !anyDuplicated(matches$url))
  with(matches, {
    stopifnot(
      team1_id != team2_id,
      win_toss == team1_id | win_toss == team2_id,
      win_game == 0 | win_game == team1_id | win_game == team2_id
    )
    (win_game == win_toss) - (win_game != 0 & win_game != win_toss)
  })
}

# A match contributes one observation, even when neither side wins.
estimate <- function(d) {
  stopifnot(length(d) >= 2, all(d %in% -1:1))
  c(
    n = length(d),
    wins = sum(d == 1),
    losses = sum(d == -1),
    neutral = sum(d == 0),
    pp = 100 * mean(d),
    se = 100 * sd(d) / sqrt(length(d))
  )
}

intervals <- function(rows) {
  out <- as.data.frame(do.call(rbind, rows))
  transform(out, lower = pp - qnorm(.975) * se, upper = pp + qnorm(.975) * se)
}

contrast <- function(a, b) {
  stopifnot(!any(a & b), !anyNA(a | b))
  function(d) {
    x <- estimate(d[a])
    y <- estimate(d[b])
    c(pp = unname(x["pp"] - y["pp"]), se = sqrt(unname(x["se"]^2 + y["se"]^2)))
  }
}

check_pairs <- function(x, matches) {
  stopifnot(nrow(x) == 2 * nrow(matches), !anyDuplicated(x[c("url", "var")]))
  for (side in c("team1", "team2")) {
    team <- x[x$var == side, ]
    team <- team[match(matches$url, team$url), ]
    stopifnot(
      team$id == matches[[paste0(side, "_id")]],
      team$wintoss == (team$id == matches$win_toss),
      team$wingame ==
        ifelse(matches$win_game == 0, .5, team$id == matches$win_game),
      team$bat_first == (team$wintoss == (matches$bat_or_bowl == 1))
    )
  }
}

archive_estimates <- function(m, w, d, rated, large) {
  lighting <- recode_lighting(m$day_n_night)
  stopifnot(lighting == w$day_n_night)
  odi <- grepl("ODI", m$type_of_match)
  t20i <- grepl("T20I", m$type_of_match)
  intl <- odi | t20i
  limited <- intl | m$type_of_match == "Twenty20"
  test <- grepl("Test", m$type_of_match)
  day <- lighting == "day match"
  dl <- m$duckworth_lewis == 1
  small <- rated & !large
  bat <- m$bat_or_bowl == 1
  adult <- !grepl("Youth", m$type_of_match)
  groups <- list(
    all = rep(TRUE, nrow(m)),
    Tests = test,
    senior_Tests = test & adult,
    men_Tests = m$type_of_match == "Test",
    first_class = m$type_of_match == "First-class",
    ODI = odi,
    T20I = t20i,
    T20_domestic = limited & !intl,
    day = limited & day,
    day_night = limited & !day,
    international_day = intl & day,
    international_pooled = intl & !day,
    ODI_day = odi & day,
    ODI_pooled = odi & !day,
    T20I_day = t20i & day,
    T20I_pooled = t20i & !day,
    DL = odi & dl,
    no_DL = odi & !dl,
    bat = bat,
    field = !bat,
    rated_close = small,
    rated_far = large,
    no_youth_flag = adult,
    known_outcome = grepl("drawn|tied", m$outcome) | m$win_game != 0
  )
  results <- intervals(lapply(groups, function(g) estimate(d[g])))
  results$bat_pct <- vapply(groups, function(g) 100 * mean(bat[g]), numeric(1))
  comparisons <- list(
    pooled_day = contrast(limited & !day, limited & day),
    intl_pooled_day = contrast(intl & !day, intl & day),
    ODI_pooled_day = contrast(odi & !day, odi & day),
    T20I_pooled_day = contrast(t20i & !day, t20i & day),
    DL_other = contrast(odi & dl, odi & !dl),
    Test_FC = contrast(test, m$type_of_match == "First-class"),
    Test_gap = contrast(test & large, test & small),
    ODI_gap = contrast(odi & large, odi & small)
  )
  gaps <- intervals(lapply(comparisons, function(f) f(d)))
  list(estimates = results, contrasts = gaps)
}

# Match the historical file order, including its unsorted lag.
archive_balance <- function(x) {
  previous_row <- ave(x$wintoss, x$name, FUN = function(v) c(NA, head(v, -1)))
  eligible <- !is.na(x$home_country)
  lower <- x$rank == ave(x$rank, x$mid, FUN = min) & x$rank > 0
  ump <- with(
    x,
    !is.na(umpire1) &
      !is.na(umpire2) &
      di_type_of_match == "International" &
      umpire >= 2
  )
  balance <- list(
    home = x$home_country,
    lag_as_stored = eligible & previous_row == 1,
    underdog_as_stored = lower & eligible,
    strict_underdog = lower & x$diff_ranks > 0,
    umpire = ump,
    umpire_after_1992 = ump & x$year > 1992
  )
  t(vapply(
    balance,
    function(g) {
      z <- x[which(g), ]
      c(wins = sum(z$wintoss), rows = nrow(z), matches = length(unique(z$mid)))
    },
    numeric(3)
  ))
}
