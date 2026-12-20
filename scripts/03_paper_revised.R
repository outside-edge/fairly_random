source("R/paper.R")
dir.create("tabs", showWarnings = FALSE)
dir.create("figs", showWarnings = FALSE)
x <- readRDS("data/derived/matches.rds")
excluded <- readRDS("data/derived/exclusions.rds")
dates <- readRDS("data/derived/date_review.rds")
results <- readRDS("data/derived/results.rds")
a <- results$estimates
b <- results$balance
g <- results$groups
d <- results$contrasts
sides <- rbind(transform(x, team = team1_id), transform(x, team = team2_id))
sides$toss <- as.integer(sides$team == sides$win_toss)
sides$score <- ifelse(sides$win_game == 0, .5, as.numeric(sides$team == sides$win_game))
fit <- function(formula) {
  model <- fixest::feols(formula, sides, vcov = ~id, fixef.rm = "none")
  stopifnot(nobs(model) == 2 * nrow(x))
  100 * fixest::coeftable(model)["toss", 1:2]
}
models <- rbind(Unadjusted = fit(score ~ toss), Team = fit(score ~ toss | team),
                Full = fit(score ~ toss | team + period + format))
stopifnot(abs(models[1, 1] - a["All", "pp"]) < 1e-8)
print(models)
saveRDS(models, "data/derived/adjusted.rds")
all_games <- a["All", ]
net <- a$wins - a$losses
names(net) <- rownames(a)
stage <- 2 * all_games$bat_pct - 100
values <- c(MatchCount = count(all_games$n), MainGap = decimal(all_games$pp), MainCI = ci(all_games),
            AdjustedGap = decimal(models[3, 1]), AdjustedSE = decimal(models[3, 2]),
            FieldNet = count(net[["Field"]]), BatNet = count(net[["Bat"]]),
            TotalNet = count(net[["All"]]), FieldShare = round(100 * net[["Field"]] / net[["All"]]),
            BatShare = decimal(all_games$bat_pct), StageGap = decimal(stage),
            RatioEstimate = decimal(100 * all_games$pp / stage))
formats <- c("All", "Test", "FC", "ODI", "T20", "IntlFormat", "OtherFormat", "Day", "Evening",
             "DL", "Standard", "TestClose", "TestFar", "ODIClose", "ODIFar", "Bat", "Field")
labels <- c("All matches", "Tests", "Other first-class", "ODIs", "T20s", "Test, ODI or T20I", "Other matches",
            "Day", "Day/night", "ODI, revised target", "Other ODI", "Tests, gap $\\leq 15$", "Tests, gap $>15$",
            "ODIs, gap $\\leq 15$", "ODIs, gap $>15$", "Chose to bat", "Chose to field")
order_groups <- c(levels(x$period), sort(unique(x$continent[!is.na(x$continent) & x$continent != ""])),
                  "Unmapped", month.name[month.name %in% rownames(g)])
stopifnot(setequal(order_groups, rownames(g)))
n_excluded <- function(reason) count(sum(excluded$status == reason))
missing <- excluded$status == "missing toss"
decisive <- sum(missing & excluded$win_game != 0)
bounds <- 100 * (net[["All"]] + c(-1, 1) * decisive) / (nrow(x) + sum(missing))
limited <- x$format %in% c("ODI", "T20")
toss <- readRDS("data/derived/toss_review.rds")
shield <- x$id %in% toss$id[toss$shield & toss$status == "restore"]
recovered <- x$id %in% toss$id[toss$status == "restore"]
values <- c(values, RecoveredCount = count(sum(recovered)),
            WomenODICount = count(sum(recovered & x$type_of_match == "Women's ODI")),
            ShieldCount = count(sum(shield)), PriorGap = decimal(100 * mean(x$margin[!shield])),
            QueenslandCount = count(sum(shield & (x$team1 == "Queensland" | x$team2 == "Queensland"))),
            RawCount = count(nrow(x) + nrow(excluded)), OtherFormat = n_excluded("other format"),
            Awarded = n_excluded("uncontested"), NoPlay = n_excluded("no result or no play"),
            MissingToss = n_excluded("missing toss"), InvalidToss = n_excluded("invalid toss"),
            MissingDecisive = count(decisive), LowBound = decimal(bounds[1]), HighBound = decimal(bounds[2]),
            CenturyCount = count(sum(dates$august_2020 != dates$august_2021)),
            MixedCount = count(sum(limited & x$day_n_night == "day/night match")),
            NightCount = count(sum(limited & x$day_n_night == "night match")),
            EveningCount = count(a["Evening", "n"]), DayCount = count(a["Day", "n"]),
            DrawCount = count(results$draws), ScheduleGap = decimal(d["Evening", "pp"]),
            ScheduleCI = ci(d["Evening", ]))
stopifnot(!anyDuplicated(names(values)), !anyNA(values), grepl("^[A-Za-z]+$", names(values)))
writeLines(sprintf("\\newcommand{\\%s}{%s}", names(values), values), "tabs/results.tex")

teams <- c(home = "Designated home", previous = "Prior toss winner", underdog = "Lower rating",
           umpires = "Both umpires")
write_table(data.frame(Team = teams[rownames(b)], "Toss wins" = count(b$wins), Matches = count(b$n),
                       "Two-sided $p$" = sprintf("%.3f", b$p), "Holm-adjusted $p$" = sprintf("%.3f", b$holm),
                       check.names = FALSE), "balance")
write_table(match_table(a[formats, ], labels), "outcomes",
            c("Overall and by format" = 5, "Source format" = 2, "Limited overs" = 2,
              "Target revision" = 2, "Rating gap" = 4, "Toss winner's decision" = 2))
write_table(match_table(g[order_groups, ], order_groups), "groups",
            c("Start year" = nlevels(x$period), "Continent" = sum(!order_groups %in% c(levels(x$period), month.name)),
              "Month in England" = sum(order_groups %in% month.name)))
plot_contrasts(d)
