# Reproduce the submission's selection in a mutually exclusive order.
sample_flow <- function(raw) {
  with(raw, {
    reason <- rep("included", nrow(raw))
    reason[!(win_toss == team1_id | win_toss == team2_id)] <- "invalid toss"
    reason[grepl("abandoned|cancelled|walkover", outcome)] <- "abandoned"
    reason[is.na(win_toss)] <- "missing toss"
    reason[grepl("No result", outcome)] <- "no result"
    reason[!bat_or_bowl %in% 1:2] <- "missing choice"
    reason[!grepl("Test|First-class|ODI|T20I|Twenty20", type_of_match)] <- "other format"
    reason
  })
}

match_margin <- function(matches) {
  stopifnot(nrow(matches) > 0, !anyDuplicated(matches$url))
  with(matches, {
    stopifnot(team1_id != team2_id, win_toss == team1_id | win_toss == team2_id,
              win_game == 0 | win_game == team1_id | win_game == team2_id)
    (win_game == win_toss) - (win_game != 0 & win_game != win_toss)
  })
}

# A match contributes one observation, even when neither side wins.
estimate <- function(d) {
  stopifnot(length(d) >= 2, all(d %in% -1:1))
  c(n = length(d), wins = sum(d == 1), losses = sum(d == -1), neutral = sum(d == 0),
    pp = 100 * mean(d), se = 100 * sd(d) / sqrt(length(d)))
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
    stopifnot(team$id == matches[[paste0(side, "_id")]],
              team$wintoss == (team$id == matches$win_toss),
              team$wingame == ifelse(matches$win_game == 0, .5, team$id == matches$win_game),
              team$bat_first == (team$wintoss == (matches$bat_or_bowl == 1)))
  }
}
