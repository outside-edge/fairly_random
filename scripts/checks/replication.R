source("R/recode.R")
source("R/replication.R")
library(readr)
library(dplyr)
library(stringr)
library(lubridate)

odi_ranks <- read_csv("data/rankings_odi.csv")
test_ranks <- read_csv("data/rankings_test.csv")
ranks <- rbind(odi_ranks, test_ranks)
ranks$format <- toupper(ranks$format)

odi_elo_ranks <- read_csv("data/elo/odi_ratings_1972_2021.csv") |>
  mutate(format = "ODI")
test_elo_ranks <- read_csv("data/elo/test_ratings_1881_2021.csv") |>
  mutate(format = "TEST")
t20_elo_ranks <- read_csv("data/elo/t20i_ratings_2006_2021.csv") |>
  mutate(format = "T20I")
elo_ranks <- rbind(odi_elo_ranks, test_elo_ranks, t20_elo_ranks)

elo_ranks <- date_parts(elo_ranks)
grounds <- read_csv("data/grounds.csv")

matches <- read_csv("data/final_output.csv")

matches <- matches |>
  filter(!bat_or_bowl %in% c(0, NA)) |>
  date_parts(weekday = TRUE)
# International can be split by men, women, youth
# Domestic matches apparently cannot be as we don't have that info.
# See: https://github.com/dwillis/cricket-stats/issues/15

matches <- matches |>
  mutate(
    women = as.integer(grepl("Women", type_of_match)),
    youth = as.integer(grepl("Youth", type_of_match)),
    unofficial = as.integer(grepl("Unofficial", type_of_match))
  )


matches <- matches |>
  mutate(
    type_of_match = case_when(
      grepl("Test", type_of_match) ~ "TEST",
      grepl("ODI", type_of_match) ~ "ODI",
      grepl("T20I", type_of_match) ~ "T20I",
      grepl("First-class", type_of_match) ~ "FC",
      grepl("List A", type_of_match) ~ "LISTA",
      grepl("Twenty20", type_of_match) ~ "T20",
      TRUE ~ type_of_match
    ),
    type_of_match2 = factor(
      type_of_match,
      levels = c("FC", "TEST", "LISTA", "ODI", "T20", "T20I")
    ),
    basic_type_of_match = case_when(
      type_of_match == "TEST" ~ "FC/TEST",
      type_of_match == "T20" ~ "T20/T20I",
      type_of_match == "LISTA" ~ "LISTA/ODI",
      .default = type_of_match
    ),
    di_type_of_match = case_when(
      type_of_match %in% c("LISTA", "T20", "FC") ~ "Domestic",
      type_of_match %in% c("TEST", "ODI", "T20I") ~ "International",
      .default = type_of_match
    )
  )
# Distinguish Men's ODI, Test, T20I from rest as rankings only for men's
matches <- matches |>
  mutate(
    men_type_of_match = if_else(
      women | youth | unofficial,
      paste0("WYU", type_of_match),
      type_of_match
    )
  )

matches <- matches |>
  mutate(
    day_n_night = recode_lighting(day_n_night)
  )

matches <- matches |>
  mutate(
    team1_spid = tolower(paste0(men_type_of_match, team1, month, year)),
    team2_spid = tolower(paste0(men_type_of_match, team2, month, year))
  )

## Rankings
# Uniques for odi and test
# It is not ranking but rating data (higher the better)
ranks <- ranks |>
  mutate(
    unique = tolower(paste0(format, country, month, year))
  ) |>
  distinct(unique, .keep_all = TRUE)


elo_ranks <- elo_ranks |>
  mutate(
    unique = tolower(paste0(format, teams, month, year))
  ) |>
  distinct(unique, .keep_all = TRUE)

matches <- matches |>
  left_join(
    ranks[, c("rank", "rating", "unique")],
    by = c("team1_spid" = "unique")
  ) |>
  rename(team1_rank = rank, team1_rating = rating)

matches <- matches |>
  left_join(
    ranks[, c("rank", "rating", "unique")],
    by = c("team2_spid" = "unique")
  ) |>
  rename(team2_rank = rank, team2_rating = rating)

matches <- matches |>
  left_join(
    elo_ranks[, c("m_ratings", "unique")],
    by = c("team1_spid" = "unique")
  ) |>
  rename(elo_team1_rating = m_ratings)

matches <- matches |>
  left_join(
    elo_ranks[, c("m_ratings", "unique")],
    by = c("team2_spid" = "unique")
  ) |>
  rename(elo_team2_rating = m_ratings)

matches$diff_ranks <- abs(matches$team1_rank - matches$team2_rank)
matches$diff_ratings <- abs(matches$team1_rating - matches$team2_rating)

matches <- matches |>
  mutate(
    diff_rating_bins = rating_bins(team1_rating - team2_rating),
    elo_diff_rating_bins = rating_bins(elo_team1_rating - elo_team2_rating),
    abs_diff_rating_bins = rating_bins(diff_ratings, c(0, .2, .4, .6, .8, 1))
  )
matches$ground <- gsub("^\\s+", "", str_trim(matches$ground))
matches[, c("ground_id", "country", "continent", "latitude", "longitude")] <-
  grounds[
    match(matches$ground, grounds$ground),
    c("ground_id", "country", "continent", "latitude", "longitude")
  ]

matches$mid <- seq_len(nrow(matches))

# The alternate analysis gives draws half credit and records ties as two non-wins.
stopifnot(
  !anyDuplicated(matches$url),
  !anyDuplicated(matches$match_id),
  matches$team1_id != matches$team2_id,
  with(matches, win_game == 0 | win_game == team1_id | win_game == team2_id)
)
matches <- matches |>
  mutate(
    draw = as.integer(grepl("Match drawn", outcome)),
    win_toss = if_else(
      win_toss == team1_id | win_toss == team2_id,
      win_toss,
      NA_real_
    ),
    team1_win_toss = as.integer(team1_id == win_toss),
    team2_win_toss = as.integer(team2_id == win_toss),
    team1_win_game = if_else(draw == 1, 0.5, as.numeric(team1_id == win_game)),
    team2_win_game = if_else(draw == 1, 0.5, as.numeric(team2_id == win_game)),
    win_toss_win_game = win_toss == win_game
  )
stopifnot(with(
  matches,
  team1_win_game + team2_win_game == (win_game != 0 | draw == 1)
))

# Home country
matches$team1_home_country <- matches$country == matches$team1
matches$team2_home_country <- matches$country == matches$team2
matches$team1_home_country[
  !matches$team1_home_country & !matches$team2_home_country
] <- NA
matches$team2_home_country[is.na(matches$team1_home_country)] <- NA

# Home country wins toss
matches$home_wins_toss <- ifelse(
  matches$team1_home_country,
  matches$team1_win_toss,
  matches$team2_win_toss
)


# It was tested out with 1 umpire beginning in 1992 and then made standard with
# 2 in 2002: http://www.espncricinfo.com/magazine/content/story/511175.html

matches <- matches |>
  mutate(
    team1_umpire1 = case_when(
      umpire_1_country == "" ~ NA,
      TRUE ~ team1 == umpire_1_country
    ),

    team2_umpire1 = case_when(
      umpire_1_country == "" ~ NA,
      TRUE ~ team2 == umpire_1_country
    ),

    team1_umpire2 = case_when(
      umpire_2_country == "" ~ NA,
      TRUE ~ team1 == umpire_2_country
    ),

    team2_umpire2 = case_when(
      umpire_2_country == "" ~ NA,
      TRUE ~ team2 == umpire_2_country
    ),

    team1_tv_umpire = case_when(
      tv_umpire_country == "" ~ NA,
      TRUE ~ team1 == tv_umpire_country
    ),

    team2_tv_umpire = case_when(
      tv_umpire_country == "" ~ NA,
      TRUE ~ team2 == tv_umpire_country
    )
  )

matches$team1_umpire <- rowSums(
  cbind(matches$team1_umpire1, matches$team1_umpire2, matches$team1_tv_umpire),
  na.rm = TRUE
)
matches$team2_umpire <- rowSums(
  cbind(matches$team2_umpire1, matches$team2_umpire2, matches$team2_tv_umpire),
  na.rm = TRUE
)


matches <- matches |>
  mutate(
    runs = margin_number(outcome, "won by an innings and (\\d+) runs"),
    wickets = margin_number(outcome, "won by (\\d+) wickets"),
    balls_remaining = margin_number(outcome, "with (\\d+) balls remaining"),
    dl_method = ifelse(
      grepl("D/L method", matches$outcome, ignore.case = TRUE),
      1,
      0
    ),
    innings = ifelse(
      grepl("won by an innings", matches$outcome, ignore.case = TRUE),
      1,
      0
    )
  )


# Add new ID vars for who won the matches
matches <- matches |>
  mutate(
    result = case_when(
      win_game == team1_id ~ "t1",
      win_game == team2_id ~ "t2",
      TRUE ~ "other"
    )
  )

dropped_matches <- matches |>
  filter(
    grepl("No result", outcome) |
      !(type_of_match %in% c("ODI", "T20", "T20I", "TEST", "FC"))
  )


write_csv(dropped_matches, "data/dropped_matches_rep.csv")

cricket <- matches |>
  filter(
    !(grepl("No result", outcome)) &
      (type_of_match %in% c("ODI", "T20", "T20I", "TEST", "FC"))
  )

write_csv(cricket, "data/match_all_rep.csv")

# Analysis
summary(lm(team1_win_game ~ team1_win_toss, cricket))

cricket |>
  filter(!grepl("WYU", men_type_of_match)) |>
  filter(!is.na(diff_ratings)) |>
  group_by(diff_rating_bins) |>
  group_modify(\(.x, .y) {
    broom::tidy(lm(team1_win_game ~ team1_win_toss, data = .x))
  }) |>
  filter(term == "team1_win_toss")

library(splines)
summary(lm(
  team1_win_game ~ team1_win_toss *
    ns(I(elo_team1_rating - elo_team2_rating), 4),
  cricket
))

cricket |>
  filter(!grepl("WYU", men_type_of_match)) |>
  filter(!is.na(elo_diff_rating_bins)) |>
  group_by(elo_diff_rating_bins) |>
  group_modify(\(.x, .y) {
    broom::tidy(lm(team1_win_game ~ team1_win_toss, data = .x))
  }) |>
  filter(term == "team1_win_toss")
