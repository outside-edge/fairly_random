# Pool the two evening labels before any sample split or estimation.
recode_lighting <- function(label) {
  stopifnot(label %in% c("day match", "day/night match", "night match"))
  ifelse(label == "day match", "day match", "day/night match")
}

scorecard_id <- function(url) {
  id <- as.integer(sub("[.]html$", "", basename(url)))
  stopifnot(!anyNA(id), !anyDuplicated(id))
  id
}

# A flagged scorecard can be absent from the later export. Override only
# documented disagreements, never every early year sharing a two-digit suffix.
reconcile_dates <- function(raw, later, log) {
  i <- match(log$id, raw$id)
  j <- match(raw$url, later$url)
  stopifnot(
    !anyDuplicated(log$id),
    !anyDuplicated(later$url),
    log$august_2020 == raw$date[i],
    log$august_2021 == later$date[j[i]],
    raw$team1_id[i] == later$team1_id[j[i]],
    raw$team2_id[i] == later$team2_id[j[i]]
  )
  changed <- which(raw$date != later$date[j])
  stopifnot(all(raw$id[changed] %in% log$id))
  log$action <- "corrected in August 2020"
  century <- log$august_2020 != log$august_2021
  stopifnot(
    substr(log$august_2020[century], 3, 10) ==
      substr(log$august_2021[century], 3, 10),
    substr(log$august_2020[century], 1, 2) == "20",
    substr(log$august_2021[century], 1, 2) == "19",
    all(
      log$toss_up[century] == log$august_2021[century] |
        log$id[century] == 1221891
    )
  )
  log$action[century] <- "use August 2021 and toss_up"
  log$action[log$id == 1221891] <- "use August 2021 (no earlier cross-check)"
  log$action[log$id == 62785] <- "keep February 12 per PCB"
  log$action[log$id == 67017] <- "use June 28 per archived scorecard"
  log$corrected <- ifelse(log$id == 67017, log$toss_up, log$august_2021)
  log$url <- raw$url[i]
  raw$date[i] <- log$corrected
  list(date = raw$date, review = log)
}

reconcile_toss <- function(raw, log) {
  i <- match(log$id, raw$id)
  control <- log$status == "control"
  restore <- log$status == "restore"
  resolved <- control | restore
  stopifnot(
    !anyNA(i),
    !anyDuplicated(log$id),
    log$url == raw$url[i],
    log$team1 == raw$team1[i],
    log$team2 == raw$team2[i],
    log$date_raw == raw$date[i],
    log$result == raw$outcome[i],
    log$status %in% c("control", "restore", "hold", "missing"),
    setequal(log$id[!control], raw$id[sample_flow(raw) == "missing toss"]),
    is.na(raw$win_toss[i[!control]]),
    !is.na(log$winner) == resolved,
    !is.na(log$choice) == resolved,
    log$choice[resolved] %in% c("bat", "field"),
    log$winner[resolved] == log$team1[resolved] |
      log$winner[resolved] == log$team2[resolved],
    grepl("^https://", log$source),
    nzchar(log$receipt)
  )
  log$verified_winner <- ifelse(
    log$winner == log$team1,
    raw$team1_id[i],
    raw$team2_id[i]
  )
  choice <- match(log$choice, c("bat", "field"))
  stopifnot(
    raw$win_toss[i[control]] == log$verified_winner[control],
    raw$bat_or_bowl[i[control]] == choice[control]
  )
  raw$win_toss[i[restore]] <- log$verified_winner[restore]
  raw$bat_or_bowl[i[restore]] <- choice[restore]
  list(matches = raw, review = log[!control, ])
}

# Match by the previous calendar month, including the January rollover.
add_ratings <- function(x, ratings) {
  key <- function(format, team, month) {
    paste(tolower(format), tolower(team), month, sep = "|")
  }
  lookup <- with(ratings, key(format, country, year * 12 + month))
  stopifnot(!anyDuplicated(lookup))
  prior <- x$year * 12 + x$month - 1
  get_rating <- function(team) {
    value <- ratings$rating[match(key(x$type_of_match, team, prior), lookup)]
    value[!x$type_of_match %in% c("Test", "ODI") | value <= 0] <- NA
    value
  }
  x$rating1 <- get_rating(x$team1)
  x$rating2 <- get_rating(x$team2)
  x$gap <- abs(x$rating1 - x$rating2)
  x
}

classify_matches <- function(x, county) {
  stopifnot(!anyDuplicated(county$id))
  i <- match(county$id, x$id)
  stopifnot(
    x$date[i] == county$date,
    pmin(x$team1[i], x$team2[i]) == county$a,
    pmax(x$team1[i], x$team2[i]) == county$b
  )
  contested <- county$uncontested == 0
  known <- x[i[contested], ]
  stopifnot(
    ifelse(known$win_toss == known$team1_id, known$team1, known$team2) ==
      county$winner[contested],
    ifelse(known$bat_or_bowl == 1, "bat", "field") == county$choice[contested]
  )
  # Eligibility for the toss effect does not require observing a subsequent choice.
  with(x, {
    status <- rep("included", nrow(x))
    status[is.na(win_toss)] <- "missing toss"
    status[
      win_toss == 0 | (win_toss != team1_id & win_toss != team2_id)
    ] <- "invalid toss"
    status[
      win_game == 0 & !grepl("^Match (drawn|tied)", outcome)
    ] <- "unknown outcome"
    status[grepl(
      "No result|abandoned|cancell?ed|walkover",
      outcome,
      ignore.case = TRUE
    )] <- "no result or no play"
    status[id %in% county$id[!contested]] <- "uncontested"
    status[type_of_match %in% c("List A", "T10")] <- "other format"
    status
  })
}

prepare_matches <- function(x, grounds, ratings) {
  x$lighting <- recode_lighting(x$day_n_night)
  x$year <- as.integer(substr(x$date, 1, 4))
  x$month <- as.integer(substr(x$date, 6, 7))
  x$period <- cut(
    x$year,
    c(-Inf, 1850, 1900, 1950, 1980, 1990, 2000, 2010, 2020),
    labels = c(
      "Through 1850",
      "1851-1900",
      "1901-1950",
      "1951-1980",
      "1981-1990",
      "1991-2000",
      "2001-2010",
      "2011-2020"
    )
  )
  x$format <- sub("^(Women's |Youth )", "", x$type_of_match)
  x$international_format <- x$format %in% c("Test", "ODI", "T20I")
  x$format[x$format %in% c("Twenty20", "T20I")] <- "T20"
  stopifnot(x$format %in% c("First-class", "Test", "ODI", "T20"))
  stopifnot(!anyDuplicated(grounds$ground))
  g <- match(trimws(x$ground), grounds$ground)
  x$country <- grounds$country[g]
  x$continent <- grounds$continent[g]
  x <- add_ratings(x, ratings)
  x$margin <- match_margin(x)
  x$bat <- x$bat_or_bowl == 1
  x
}
