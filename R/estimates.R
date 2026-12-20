summarize_groups <- function(x, masks) {
  out <- intervals(lapply(masks, function(mask) estimate(x$margin[mask])))
  out$bat_pct <- vapply(
    masks,
    function(mask) 100 * mean(x$bat[mask]),
    numeric(1)
  )
  out
}
summarize_by <- function(x, v) {
  masks <- lapply(unique(v[!is.na(v)]), function(value) !is.na(v) & v == value)
  names(masks) <- unique(v[!is.na(v)])
  summarize_groups(x, masks)
}

estimate_matches <- function(x) {
  limited <- x$format %in% c("ODI", "T20")
  day <- x$lighting == "day match"
  odi <- x$format == "ODI"
  test <- x$format == "Test"
  dl <- x$duckworth_lewis == 1
  close <- !is.na(x$gap) & x$gap <= 15
  far <- !is.na(x$gap) & x$gap > 15
  groups <- list(
    All = rep(TRUE, nrow(x)),
    Test = test,
    FC = x$format == "First-class",
    ODI = odi,
    T20 = x$format == "T20",
    IntlFormat = x$international_format,
    OtherFormat = !x$international_format,
    Day = limited & day,
    Evening = limited & !day,
    DL = odi & dl,
    Standard = odi & !dl,
    TestClose = test & close,
    TestFar = test & far,
    ODIClose = odi & close,
    ODIFar = odi & far,
    Bat = x$bat,
    Field = !x$bat,
    Common = x$archive == "included",
    Added = x$type_of_match == "Women's T20"
  )
  results <- summarize_groups(x, groups)
  gaps <- intervals(lapply(
    list(
      Evening = contrast(groups$Evening, groups$Day),
      DL = contrast(groups$DL, groups$Standard),
      Test = contrast(groups$TestFar, groups$TestClose),
      ODI = contrast(groups$ODIFar, groups$ODIClose)
    ),
    function(f) f(x$margin)
  ))
  region <- ifelse(
    is.na(x$continent) | x$continent == "",
    "Unmapped",
    x$continent
  )
  england <- !is.na(x$country) & x$country == "England"
  slices <- rbind(
    summarize_by(x, as.character(x$period)),
    summarize_by(x, region),
    summarize_by(x, ifelse(england, month.name[x$month], NA))
  )
  list(estimates = results, contrasts = gaps, groups = slices)
}

adjusted_estimates <- function(x) {
  sides <- rbind(transform(x, team = team1_id), transform(x, team = team2_id))
  sides$toss <- as.integer(sides$team == sides$win_toss)
  sides$score <- ifelse(
    sides$win_game == 0,
    .5,
    as.numeric(sides$team == sides$win_game)
  )
  fit <- function(formula) {
    model <- fixest::feols(formula, sides, vcov = ~id, fixef.rm = "none")
    stopifnot(nobs(model) == 2 * nrow(x))
    100 * fixest::coeftable(model)["toss", 1:2]
  }
  rbind(
    Unadjusted = fit(score ~ toss),
    Team = fit(score ~ toss | team),
    Full = fit(score ~ toss | team + period + format)
  )
}
