# Match the exports to the source rather than to one another.
kept <- read.csv("data/match_all_rep.csv")
dropped <- read.csv("data/dropped_matches_rep.csv")
raw <- read.csv("data/final_output.csv")
raw <- raw[raw$bat_or_bowl %in% 1:2, ]
both <- rbind(kept, dropped)
stopifnot(nrow(kept) == 32768, nrow(dropped) == 23225,
          !anyDuplicated(both$match_id), !anyDuplicated(both$url),
          setequal(raw$url, both$url), nrow(raw) == nrow(both))
src <- raw[match(both$url, raw$url), ]
stopifnot(src$match_id == both$match_id, src$team1_id == both$team1_id,
          src$team2_id == both$team2_id, src$win_game == both$win_game)
decided <- src$win_game != 0
draw <- grepl("^Match drawn", src$outcome)
score <- both$team1_win_game + both$team2_win_game
stopifnot(all(score[decided] == 1), all(score[!decided & !draw] == 0),
          all(both$team1_win_game[draw] == .5), all(both$team2_win_game[draw] == .5))
winner <- ifelse(both$team1_win_game == 1, both$team1_id, both$team2_id)
stopifnot(winner[decided] == src$win_game[decided])
valid <- src$win_toss == src$team1_id | src$win_toss == src$team2_id
valid[is.na(valid)] <- FALSE
stopifnot(all(is.na(both$win_toss[!valid])), all(is.na(both$home_wins_toss[!valid])),
          all(is.na(both$win_toss_win_game[!valid])),
          both$win_toss[valid] == src$win_toss[valid],
          both$team1_win_toss[valid] + both$team2_win_toss[valid] == 1,
          both$win_toss_win_game[valid] == (src$win_toss[valid] == src$win_game[valid]))
cat("Checked", nrow(both), "distinct scorecards and", sum(decided), "decisive results.\n")
