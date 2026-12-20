# The previous game must have a unique date within the team's retained history.
# Do not skip over a doubleheader to find a more convenient predecessor.
previous_games <- function(x) {
  n <- nrow(x)
  teams <- c(x$team1_id, x$team2_id)
  dates <- rep(x$date, 2)
  ord <- order(teams, dates)
  tied <- duplicated(data.frame(teams, dates)) |
    duplicated(data.frame(teams, dates), fromLast = TRUE)
  prev <- rep(NA_integer_, 2 * n)
  prev[ord[-1]] <- head(ord, -1)
  prev[which(tied | tied[prev] | teams != teams[prev])] <- NA_integer_
  prev
}

side_test <- function(won, first, second) {
  use <- which(xor(first, second))
  k <- sum(won[use] == first[use])
  c(wins = k, n = length(use), p = binom.test(k, length(use))$p.value)
}

# Both teams can have won their previous toss. In those matches neither
# is a unique comparison side. Rebuild eligibility under each simulated schedule.
lag_test <- function(x, draws = 4999L) {
  n <- nrow(x)
  prev <- previous_games(x)
  first <- prev[seq_len(n)]
  second <- prev[n + seq_len(n)]
  ok <- !is.na(first) & !is.na(second)
  prior <- function(index) {
    index <- index[ok]
    list(row = (index - 1L) %% n + 1L, side = ifelse(index <= n, 1L, -1L))
  }
  a <- prior(first)
  b <- prior(second)
  counts <- function(coins) {
    a_won <- coins[a$row, , drop = FALSE] * a$side
    b_won <- coins[b$row, , drop = FALSE] * b$side
    sign <- (a_won - b_won) / 2
    total <- colSums(abs(sign))
    net <- colSums(sign * coins[ok, , drop = FALSE])
    rbind(
      wins = (total + net) / 2,
      n = total,
      statistic = abs(net) / sqrt(total)
    )
  }
  observed <- counts(matrix(ifelse(x$win_toss == x$team1_id, 1L, -1L)))
  extreme <- 0L
  for (start in seq.int(1L, draws, by = 32L)) {
    size <- min(32L, draws - start + 1L)
    coins <- matrix(2L * sample.int(2L, n * size, replace = TRUE) - 3L, n)
    extreme <- extreme +
      sum(counts(coins)["statistic", ] >= observed["statistic", ])
  }
  c(observed[c("wins", "n"), 1], p = (extreme + 1) / (draws + 1))
}

balance_tests <- function(x, draws) {
  won <- x$win_toss == x$team1_id
  # For the nationality diagnostic restrict to two known on-field officials.
  country <- function(name) {
    sub(" (Women|Under-19s|Young Cricketers)$", "", name)
  }
  both <- function(team) {
    x$international_format &
      x$umpire_1_country == country(team) &
      x$umpire_2_country == country(team)
  }
  result <- rbind(
    home = side_test(
      won,
      x$home_team_id == x$team1_id,
      x$home_team_id == x$team2_id
    ),
    previous = lag_test(x, draws),
    underdog = side_test(won, x$rating1 < x$rating2, x$rating2 < x$rating1),
    umpires = side_test(won, both(x$team1), both(x$team2))
  )
  cbind(result, holm = p.adjust(result[, "p"], "holm"))
}
