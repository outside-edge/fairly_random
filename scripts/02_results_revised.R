source("R/audit.R")
source("R/balance.R")
x <- readRDS("data/derived/matches.rds")
limited <- x$format %in% c("ODI", "T20")
day <- x$lighting == "day match"
odi <- x$format == "ODI"
test <- x$format == "Test"
dl <- x$duckworth_lewis == 1
close <- !is.na(x$gap) & x$gap <= 15
far <- !is.na(x$gap) & x$gap > 15
groups <- list(
  All = rep(TRUE, nrow(x)), Test = test, FC = x$format == "First-class", ODI = odi, T20 = x$format == "T20",
  IntlFormat = x$international_format, OtherFormat = !x$international_format,
  Day = limited & day, Evening = limited & !day, DL = odi & dl, Standard = odi & !dl,
  TestClose = test & close, TestFar = test & far, ODIClose = odi & close, ODIFar = odi & far,
  Bat = x$bat, Field = !x$bat, Common = x$archive == "included", Added = x$type_of_match == "Women's T20"
)
summarize_groups <- function(masks) {
  out <- intervals(lapply(masks, function(mask) estimate(x$margin[mask])))
  out$bat_pct <- vapply(masks, function(mask) 100 * mean(x$bat[mask]), numeric(1))
  out
}
results <- summarize_groups(groups)
print(round(results, 3))
gaps <- intervals(lapply(list(
  Evening = contrast(groups$Evening, groups$Day), DL = contrast(groups$DL, groups$Standard),
  Test = contrast(groups$TestFar, groups$TestClose), ODI = contrast(groups$ODIFar, groups$ODIClose)
), function(f) f(x$margin)))
print(round(gaps, 3))
region <- ifelse(is.na(x$continent) | x$continent == "", "Unmapped", x$continent)
england <- !is.na(x$country) & x$country == "England"
by_group <- function(v) {
  masks <- lapply(unique(v[!is.na(v)]), function(value) !is.na(v) & v == value)
  names(masks) <- unique(v[!is.na(v)])
  summarize_groups(masks)
}
slices <- rbind(by_group(as.character(x$period)), by_group(region), by_group(ifelse(england, month.name[x$month], NA)))
print(round(slices, 3))
draws <- 4999L
balance <- as.data.frame(balance_tests(x, draws))
print(balance)

saveRDS(list(estimates = results, contrasts = gaps, groups = slices, balance = balance, draws = draws),
        "data/derived/results.rds")
