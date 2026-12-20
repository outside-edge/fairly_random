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
reconcile_dates <- function(raw, later) {
  log <- read.csv("data/raw/date_evidence.csv")
  i <- match(log$id, raw$id)
  j <- match(raw$url, later$url)
  stopifnot(!anyDuplicated(log$id), !anyDuplicated(later$url),
            log$august_2020 == raw$date[i], log$august_2021 == later$date[j[i]],
            raw$team1_id[i] == later$team1_id[j[i]], raw$team2_id[i] == later$team2_id[j[i]])
  changed <- which(raw$date != later$date[j])
  stopifnot(all(raw$id[changed] %in% log$id))
  log$action <- "corrected in August 2020"
  century <- log$august_2020 != log$august_2021
  stopifnot(substr(log$august_2020[century], 3, 10) == substr(log$august_2021[century], 3, 10),
            substr(log$august_2020[century], 1, 2) == "20", substr(log$august_2021[century], 1, 2) == "19",
            all(log$toss_up[century] == log$august_2021[century] | log$id[century] == 1221891))
  log$action[century] <- "use August 2021 and toss_up"
  log$action[log$id == 1221891] <- "use August 2021 (no earlier cross-check)"
  log$action[log$id == 62785] <- "keep February 12 per PCB"
  log$action[log$id == 67017] <- "use June 28 per archived scorecard"
  log$corrected <- ifelse(log$id == 67017, log$toss_up, log$august_2021)
  log$url <- raw$url[i]
  saveRDS(log, "data/derived/date_review.rds")
  raw$date[i] <- log$corrected
  raw$date
}

reconcile_toss <- function(raw, later) {
  evidence <- read.csv("data/raw/toss_evidence.csv", colClasses = c(choice = "character", html = "character"))
  cards <- read.csv("data/raw/toss_candidates.csv")
  idx <- match(evidence$id, raw$id)
  log <- raw[idx, c("id", "date", "type_of_match", "team1", "team2", "bat_or_bowl", "url")]
  stopifnot(!anyDuplicated(evidence$id), setequal(evidence$id, raw$id[sample_flow(raw) == "missing toss"]),
            is.na(raw$win_toss[idx]), is.na(evidence$toss_up) | evidence$toss_up == raw$team2_id[idx],
            is.na(evidence$choice) | evidence$choice == "", is.na(evidence$html) | evidence$html == "",
            identical(evidence$later, later$win_toss[match(log$url, later$url)]))
  log$legacy_team2_default <- !is.na(evidence$toss_up)
  log$html_toss_blank <- !is.na(evidence$html)
  log$action <- ifelse(log$legacy_team2_default, "exclude: fallback team 2", "exclude: no winner observed")
  log$source <- cards$source[match(log$id, cards$id)]
  log$action[!is.na(log$source)] <- "exclude: possible batting-first default"
  log$action[log$id == 220410] <- "exclude: single archival report, modern record blank"
  log$source[log$id == 220410] <- paste0(
    "https://i.imgci.com/db/ARCHIVE/1970S/1970/R-O-W_IN_ENG/", "R-O-W_ENG_17-22JUN1970.html"
  )
  # PCB scorecard 7326 and the later ESPN export agree about the winner.
  confirmed <- which(log$id == 67505)
  row <- idx[confirmed]
  stopifnot(length(row) == 1, raw$team1[row] == "Sri Lanka Women", raw$team2[row] == "Pakistan Women",
            raw$date[row] == "1998-04-17", evidence$later[confirmed] == raw$team1_id[row])
  log$source[confirmed] <- "https://www.pcb.com.pk/match_detail.php?match_id=7326"
  log$action[confirmed] <- "restore: Sri Lanka Women chose to bat"
  raw$win_toss[row] <- raw$team1_id[row]
  raw$bat_or_bowl[row] <- 1L
  log$verified_winner <- raw$win_toss[idx]
  saveRDS(log, "data/derived/toss_review.rds")
  raw
}

# Match by the previous calendar month, including the January rollover.
add_ratings <- function(x, ratings) {
  key <- function(format, team, month) paste(tolower(format), tolower(team), month, sep = "|")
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
  stopifnot(x$date[i] == county$date, pmin(x$team1[i], x$team2[i]) == county$a,
            pmax(x$team1[i], x$team2[i]) == county$b)
  contested <- county$uncontested == 0
  known <- x[i[contested], ]
  stopifnot(ifelse(known$win_toss == known$team1_id, known$team1, known$team2) == county$winner[contested],
            ifelse(known$bat_or_bowl == 1, "bat", "field") == county$choice[contested])
  # Eligibility for the toss effect does not require observing a subsequent choice.
  with(x, {
    status <- rep("included", nrow(x))
    status[is.na(win_toss)] <- "missing toss"
    status[win_toss == 0 | (win_toss != team1_id & win_toss != team2_id)] <- "invalid toss"
    status[win_game == 0 & !grepl("^Match (drawn|tied)", outcome)] <- "unknown outcome"
    status[grepl("No result|abandoned|cancell?ed|walkover", outcome, ignore.case = TRUE)] <- "no result or no play"
    status[id %in% county$id[!contested]] <- "uncontested"
    status[type_of_match %in% c("List A", "T10")] <- "other format"
    status
  })
}
