source("R/recode.R")
source("R/balance.R")
stopifnot(identical(recode_lighting(c("night match", "day/night match", "day match")),
                    c("day/night match", "day/night match", "day match")),
          inherits(try(recode_lighting("unknown"), silent = TRUE), "try-error"))
games <- data.frame(team1 = "A", team2 = "B", type_of_match = c("ODI", "Test", "Women's ODI"),
                    year = 2010, month = 1)
lookup <- data.frame(country = c("A", "B", "A", "B", "B"), format = c("ODI", "ODI", "Test", "Test", "ODI"),
                     year = c(rep(2009, 4), 2010), month = c(rep(12, 4), 1), rating = c(80, 95, 90, 0, 101))
stopifnot(identical(add_ratings(games, lookup)$gap, c(15, NA_real_, NA_real_)))
schedule <- data.frame(team1_id = c(1, 2, 1, 1, 1), team2_id = c(2, 1, 2, 2, 2), date = c(4, 1, 2, 2, 3))
stopifnot(identical(previous_games(schedule), c(5L, rep(NA_integer_, 4), 10L, rep(NA_integer_, 4))))
x <- readRDS("data/derived/matches.rds")
excluded <- readRDS("data/derived/exclusions.rds")
dates <- readRDS("data/derived/date_review.rds")
toss <- readRDS("data/derived/toss_review.rds")
stopifnot(nrow(x) == 36788, !anyDuplicated(c(x$id, excluded$id)), nrow(x) + nrow(excluded) == 56328,
          sum(excluded$status == "uncontested") == 221, excluded$status[excluded$id == 595129] == "unknown outcome",
          nrow(dates) == 514, sum(dates$august_2020 != dates$august_2021) == 206,
          x$date[match(356498, x$id)] == "1920-12-24", x$date[match(67017, x$id)] == "1986-06-28",
          nrow(toss) == 1272, sum(is.na(toss$verified_winner)) == 1176, x$win_toss[match(67505, x$id)] == 3672,
          x$win_toss[match(67452, x$id)] == 3867, x$bat[match(67452, x$id)], x$margin[match(67452, x$id)] == 0,
          x$bat[match(67505, x$id)], sum(x$margin) == 649, sum(x$margin[!x$bat]) == 644,
          sum(x$gap == 0, na.rm = TRUE) == 72, sum(x$gap == 15, na.rm = TRUE) == 86)
b <- readRDS("data/derived/results.rds")$balance
stopifnot(b$n == c(32644, 19751, 3463, 4850), b$wins == c(16428, 9897, 1721, 2479),
          b$holm >= b$p, sum(x$gap > 0, na.rm = TRUE) == b["underdog", "n"])
cat("Revised sample and balance checks passed.\n")

# Reconcile the change in net wins against the recorded winner IDs.
new_t20 <- x[x$type_of_match == "Women's T20", ]
won <- new_t20$win_game == new_t20$win_toss
lost <- new_t20$win_game != 0 & !won
stopifnot(sum(won & new_t20$bat) == 344, sum(lost & new_t20$bat) == 371,
          sum(won & !new_t20$bat) == 320, sum(lost & !new_t20$bat) == 280)
old <- readRDS("data/derived/audit.rds")$estimates
net <- old$wins - old$losses
names(net) <- rownames(old)
shield <- x[x$id %in% toss$id[toss$shield & toss$status == "restore"], ]
stopifnot(nrow(shield) == 78, sum(shield$margin == 1) == 20, sum(shield$margin == -1) == 24,
          sum(shield$margin == 0) == 34, sum(shield$team1 == "Queensland" | shield$team2 == "Queensland") == 58,
          x$date[match(357349, x$id)] == "1981-03-07", x$date[match(357359, x$id)] == "1981-12-17",
          x$win_toss[match(357251, x$id)] == 510, x$bat[match(357251, x$id)],
          x$win_toss[match(357253, x$id)] == 438, !x$bat[match(357253, x$id)])
restored <- x[x$id %in% toss$id[toss$status == "restore"], ]
stopifnot(nrow(restored) == 96, sum(restored$type_of_match == "Women's ODI") == 12,
          x$win_toss[match(313854, x$id)] == 3061, !x$bat[match(313854, x$id)],
          !any(x$id %in% c(406869, 406629, 67156, 67157)))
for (bat in c(FALSE, TRUE)) {
  before <- net[if (bat) "bat" else "field"]
  added <- sum((won - lost)[new_t20$bat == bat]) + sum(restored$margin[restored$bat == bat])
  stopifnot(before + added == sum(x$margin[x$bat == bat]))
}
