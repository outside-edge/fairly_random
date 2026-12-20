source("R/audit.R")
old <- read.csv("data/raw/matches.csv.gz")
old$key <- sub("[.]html$", "", basename(old$url))
old$flow <- sample_flow(old)
stopifnot(!anyDuplicated(old$key))
m <- subset(old, flow == "included")
missing <- subset(old, flow == "missing toss")
m$toss <- ifelse(m$win_toss == m$team1_id, m$team1, m$team2)
m$choice <- ifelse(m$bat_or_bowl == 1, "bat", "field")

# The historical CSV contains a reused match ID. Use scorecard stems on both sides.
for (path in c(
  "../toss_up/data/final_output.csv",
  "../get_cricket_data/data/final_output.csv",
  "../side_order/data/cricket_matches.csv"
)) {
  other <- read.csv(path, strip.white = TRUE)
  id <- sub("[.]html$", "", basename(other$url))
  if (grepl("get_cricket_data", path)) {
    id <- other$match_id
    id[duplicated(id) | duplicated(id, fromLast = TRUE)] <- NA
  }
  stopifnot(!anyDuplicated(na.omit(id)))
  index <- match(m$key, id)
  choice <- as.character(other$bat_or_bowl[index])
  choice[choice %in% "1"] <- "bat"
  choice[choice %in% c("2", "bowl")] <- "field"
  known <- choice %in% c("bat", "field")
  cat(path, "\n")
  print(c(
    shared = sum(!is.na(index)),
    known = sum(known),
    different = sum(choice[known] != m$choice[known])
  ))
  if (grepl("toss_up", path)) {
    recovered <- other[which(id %in% missing$key), ]
    print(table(
      recovered$win_toss == recovered$team2_id,
      recovered$bat_or_bowl,
      useNA = "always"
    ))
  }
}
side <- read.csv("../side_order/data/build/matches.csv")
stopifnot(!anyDuplicated(side$match_id))
ix <- match(m$key, side$match_id)
print(c(
  side_order_shared = sum(!is.na(ix)),
  different_dates = sum(m$date != side$start_date[ix], na.rm = TRUE)
))

# The player_value T20I build begins in 2021. The underlying archive goes back further.
root <- if (dir.exists("../player_value/data/raw/cricsheet")) {
  "../player_value"
} else {
  "../war"
}
check_card <- function(path) {
  info <- jsonlite::fromJSON(path, simplifyVector = FALSE)$info
  c(
    date = info$dates[[1]],
    winner = info$toss$winner,
    choice = info$toss$decision
  )
}
for (format in c("odis", "tests", "t20is")) {
  folder <- file.path(root, "data/raw/cricsheet", format)
  files <- list.files(folder, pattern = "[.]json$")
  ids <- sub("[.]json$", "", files)
  rows <- which(ids %in% m$key)
  stopifnot(length(rows) > 0)
  ref <- t(vapply(file.path(folder, files[rows]), check_card, character(3)))
  local <- m[match(ids[rows], m$key), ]
  stopifnot(ref[, "date"] == local$date)
  bad <- sub(" Women$", "", local$toss) != ref[, "winner"]
  cat(format, "\n")
  print(c(
    shared = nrow(ref),
    toss_names = sum(bad),
    decisions = sum(ref[, "choice"] != local$choice),
    missing_toss_overlap = sum(missing$key %in% ids)
  ))
  if (any(bad)) {
    print(data.frame(
      id = local$key[bad],
      archived = local$toss[bad],
      upstream = ref[bad, "winner"]
    ))
  }
}
