source("R/audit.R")
source("R/recode.R")
dir.create("data/derived", showWarnings = FALSE)
raw <- read.csv("data/raw/matches.csv.gz")
new <- read.csv("data/final_output.csv")
raw$id <- scorecard_id(raw$url)
raw$archive <- sample_flow(raw)
raw$date <- reconcile_dates(raw, new)
raw <- reconcile_toss(raw, new)
raw$status <- classify_matches(raw, read.csv("data/raw/county_tosses.csv"))
print(table(raw$archive, raw$status))
excluded <- raw[raw$status != "included", c("id", "date", "type_of_match", "archive", "status", "url", "win_game")]
saveRDS(excluded, "data/derived/exclusions.rds")
x <- raw[raw$status == "included", ]
print(table(x$type_of_match, x$day_n_night))
stopifnot(x$bat_or_bowl %in% 1:2, !anyNA(as.Date(x$date)), max(x$date) <= "2020-06-30")
x$lighting <- recode_lighting(x$day_n_night)
x$year <- as.integer(substr(x$date, 1, 4))
x$month <- as.integer(substr(x$date, 6, 7))
x$period <- cut(x$year, c(-Inf, 1850, 1900, 1950, 1980, 1990, 2000, 2010, 2020),
                labels = c("Through 1850", "1851-1900", "1901-1950", "1951-1980", "1981-1990",
                           "1991-2000", "2001-2010", "2011-2020"))
x$format <- sub("^(Women's |Youth )", "", x$type_of_match)
x$international_format <- x$format %in% c("Test", "ODI", "T20I")
x$format[x$format %in% c("Twenty20", "T20I")] <- "T20"
stopifnot(x$format %in% c("First-class", "Test", "ODI", "T20"))
grounds <- read.csv("data/grounds.csv")
stopifnot(!anyDuplicated(grounds$ground))
g <- match(trimws(x$ground), grounds$ground)
x$country <- grounds$country[g]
x$continent <- grounds$continent[g]
x <- add_ratings(x, rbind(read.csv("data/rankings_test.csv"), read.csv("data/rankings_odi.csv")))
x$margin <- match_margin(x)
x$bat <- x$bat_or_bowl == 1
saveRDS(x, "data/derived/matches.rds")
