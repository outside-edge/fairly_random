count <- function(n) format(n, big.mark = ",", trim = TRUE)
decimal <- function(value) sprintf("%.2f", value)
ci <- function(t) sprintf("[$%.2f$, $%.2f$]", t$lower, t$upper)

latex_table <- function(data, blocks = NULL) {
  stopifnot(!anyNA(data))
  tab <- knitr::kable(
    data,
    format = "latex",
    booktabs = TRUE,
    row.names = FALSE,
    escape = FALSE,
    align = c("l", rep("r", ncol(data) - 1)),
    linesep = ""
  )
  if (!is.null(blocks)) {
    stopifnot(sum(blocks) == nrow(data))
    tab <- kableExtra::pack_rows(tab, index = blocks, indent = FALSE)
  }
  tab
}

match_table <- function(t, labels) {
  data.frame(
    Group = labels,
    Matches = count(t$n),
    Wins = count(t$wins),
    Losses = count(t$losses),
    "Gap (pp)" = sprintf("$%.2f$", t$pp),
    "95\\% interval" = ci(t),
    "Bat (\\%)" = decimal(t$bat_pct),
    check.names = FALSE
  )
}

plot_contrasts <- function(d) {
  labels <- c(
    Evening = "Day/night minus day",
    DL = "Revised minus other ODI",
    Test = "Tests, wide minus close",
    ODI = "ODIs, wide minus close"
  )
  stopifnot(
    setequal(rownames(d), names(labels)),
    d$lower <= d$pp,
    d$pp <= d$upper
  )
  d$comparison <- factor(labels[rownames(d)], levels = rev(labels))
  plot <- ggplot2::ggplot(d, ggplot2::aes(x = pp, y = comparison)) +
    ggplot2::geom_vline(xintercept = 0, colour = "grey40", linewidth = .4) +
    ggplot2::geom_pointrange(
      ggplot2::aes(xmin = lower, xmax = upper),
      colour = "#08519C",
      linewidth = .55,
      shape = 16
    ) +
    ggplot2::scale_x_continuous(breaks = scales::breaks_width(5)) +
    ggplot2::labs(
      x = "Difference in toss advantages (percentage points)",
      y = NULL
    ) +
    ggplot2::theme_minimal(base_size = 11, base_family = "sans") +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_blank(),
      axis.text = ggplot2::element_text(colour = "grey15")
    )
  plot
}

paper_values <- function(x, excluded, dates, toss, results, models) {
  a <- results$estimates
  d <- results$contrasts
  all_games <- a["All", ]
  net <- a$wins - a$losses
  names(net) <- rownames(a)
  stage <- 2 * all_games$bat_pct - 100
  values <- c(
    MatchCount = count(all_games$n),
    MainGap = decimal(all_games$pp),
    MainCI = ci(all_games),
    AdjustedGap = decimal(models[3, 1]),
    AdjustedSE = decimal(models[3, 2]),
    FieldNet = count(net[["Field"]]),
    BatNet = count(net[["Bat"]]),
    TotalNet = count(net[["All"]]),
    FieldShare = round(100 * net[["Field"]] / net[["All"]]),
    BatShare = decimal(all_games$bat_pct),
    StageGap = decimal(stage),
    RatioEstimate = decimal(100 * all_games$pp / stage)
  )
  n_excluded <- function(reason) count(sum(excluded$status == reason))
  missing <- excluded$status == "missing toss"
  decisive <- sum(missing & excluded$win_game != 0)
  bounds <- 100 *
    (net[["All"]] + c(-1, 1) * decisive) /
    (nrow(x) + sum(missing))
  limited <- x$format %in% c("ODI", "T20")
  shield <- x$id %in% toss$id[toss$shield & toss$status == "restore"]
  recovered <- x$id %in% toss$id[toss$status == "restore"]
  values <- c(
    values,
    RecoveredCount = count(sum(recovered)),
    WomenODICount = count(sum(recovered & x$type_of_match == "Women's ODI")),
    ShieldCount = count(sum(shield)),
    PriorGap = decimal(100 * mean(x$margin[!shield])),
    QueenslandCount = count(sum(
      shield & (x$team1 == "Queensland" | x$team2 == "Queensland")
    )),
    RawCount = count(nrow(x) + nrow(excluded)),
    OtherFormat = n_excluded("other format"),
    Awarded = n_excluded("uncontested"),
    NoPlay = n_excluded("no result or no play"),
    MissingToss = n_excluded("missing toss"),
    InvalidToss = n_excluded("invalid toss"),
    MissingDecisive = count(decisive),
    LowBound = decimal(bounds[1]),
    HighBound = decimal(bounds[2]),
    CenturyCount = count(sum(dates$august_2020 != dates$august_2021)),
    MixedCount = count(sum(limited & x$day_n_night == "day/night match")),
    NightCount = count(sum(limited & x$day_n_night == "night match")),
    EveningCount = count(a["Evening", "n"]),
    DayCount = count(a["Day", "n"]),
    DrawCount = count(results$draws),
    ScheduleGap = decimal(d["Evening", "pp"]),
    ScheduleCI = ci(d["Evening", ])
  )
  stopifnot(
    !anyDuplicated(names(values)),
    !anyNA(values),
    grepl("^[A-Za-z]+$", names(values))
  )
  values
}

paper_tables <- function(x, results) {
  a <- results$estimates
  b <- results$balance
  g <- results$groups
  formats <- c(
    "All",
    "Test",
    "FC",
    "ODI",
    "T20",
    "IntlFormat",
    "OtherFormat",
    "Day",
    "Evening",
    "DL",
    "Standard",
    "TestClose",
    "TestFar",
    "ODIClose",
    "ODIFar",
    "Bat",
    "Field"
  )
  labels <- c(
    "All matches",
    "Tests",
    "Other first-class",
    "ODIs",
    "T20s",
    "Test, ODI or T20I",
    "Other matches",
    "Day",
    "Day/night",
    "ODI, revised target",
    "Other ODI",
    "Tests, gap $\\leq 15$",
    "Tests, gap $>15$",
    "ODIs, gap $\\leq 15$",
    "ODIs, gap $>15$",
    "Chose to bat",
    "Chose to field"
  )
  order_groups <- c(
    levels(x$period),
    sort(unique(x$continent[!is.na(x$continent) & x$continent != ""])),
    "Unmapped",
    month.name[month.name %in% rownames(g)]
  )
  stopifnot(setequal(order_groups, rownames(g)))
  teams <- c(
    home = "Designated home",
    previous = "Prior toss winner",
    underdog = "Lower rating",
    umpires = "Both umpires"
  )
  balance <- latex_table(data.frame(
    Team = teams[rownames(b)],
    "Toss wins" = count(b$wins),
    Matches = count(b$n),
    "Two-sided $p$" = sprintf("%.3f", b$p),
    "Holm-adjusted $p$" = sprintf("%.3f", b$holm),
    check.names = FALSE
  ))
  outcomes <- latex_table(
    match_table(a[formats, ], labels),
    c(
      "Overall and by format" = 5,
      "Source format" = 2,
      "Limited overs" = 2,
      "Target revision" = 2,
      "Rating gap" = 4,
      "Toss winner's decision" = 2
    )
  )
  groups <- latex_table(
    match_table(g[order_groups, ], order_groups),
    c(
      "Start year" = nlevels(x$period),
      "Continent" = sum(!order_groups %in% c(levels(x$period), month.name)),
      "Month in England" = sum(order_groups %in% month.name)
    )
  )
  list(balance = balance, outcomes = outcomes, groups = groups)
}
