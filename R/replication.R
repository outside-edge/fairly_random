date_parts <- function(data, weekday = FALSE) {
  dates <- lubridate::ymd(stringr::str_trim(data$date))
  data$day <- lubridate::day(dates)
  data$month <- lubridate::month(dates)
  data$year <- lubridate::year(dates)
  if (weekday) {
    data$day_of_week <- weekdays(dates)
  }
  data
}

rating_bins <- function(gap, probs = seq(0, 1, length.out = 5)) {
  cut(
    gap,
    breaks = quantile(gap, probs = probs, na.rm = TRUE),
    labels = FALSE,
    include.lowest = TRUE
  )
}

margin_number <- function(outcome, pattern) {
  as.numeric(stringr::str_match(
    outcome,
    stringr::regex(pattern, ignore_case = TRUE)
  )[, 2])
}
