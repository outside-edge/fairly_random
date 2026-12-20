source("R/audit.R")
fixture <- data.frame(url = letters[1:4], team1_id = 10, team2_id = 20,
                      win_toss = c(10, 20, 10, 20), win_game = c(10, 10, 0, 20))
stopifnot(all(match_margin(fixture) == c(1, -1, 0, 1)))
reject <- function(expr) stopifnot(inherits(try(force(expr), silent = TRUE), "try-error"))
reject(match_margin(fixture[0, ]))
reject(match_margin(rbind(fixture, fixture)))
reject(match_margin(transform(fixture, win_toss = 30)))
reject(match_margin(transform(fixture, win_game = NA)))
reject(contrast(c(TRUE, FALSE), c(TRUE, TRUE)))
audit <- readRDS("data/derived/audit.rds")
a <- audit$estimates
b <- audit$contrasts
stopifnot(a["all", "n"] == 35357, a["all", "wins"] == 13871, a["all", "losses"] == 13233,
          a["Tests", "n"] == 2782, a["day_night", "n"] == 3556,
          a["international_pooled", "n"] == 2291, a["DL", "wins"] == 160,
          a["all", "n"] == sum(a[c("bat", "field"), "n"]),
          all(a$n == a$wins + a$losses + a$neutral),
          abs(b["pooled_day", "pp"] - 100 * (117 / 3556 + 25 / 11223)) < 1e-10)
# Verify the analytic interval against a two-sample Welch standard error.
expand <- function(g) rep(c(100, -100, 0), unlist(a[g, c("wins", "losses", "neutral")]))
stopifnot(abs(t.test(expand("day_night"), expand("day"))$stderr - b["pooled_day", "se"]) < 1e-10)
net <- a$wins - a$losses
names(net) <- rownames(a)
stopifnot(net["field"] == 599, net["bat"] == 39,
          net["field"] + net["bat"] == net["all"], round(100 * net["field"] / net["all"]) == 94)
cat("Audit checks passed.\n")
