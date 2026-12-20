x <- readRDS("data/derived/matches.rds")
a <- readRDS("data/derived/results.rds")$estimates
for (name in c("Bat", "Field")) {
  matches <- x[x$bat == (name == "Bat"), ]
  stopifnot(a[name, "wins"] == sum(matches$win_game == matches$win_toss),
            a[name, "losses"] == sum(matches$win_game != 0 & matches$win_game != matches$win_toss))
}
lines <- readLines("tabs/outcomes.tex")
stopifnot(any(grepl("All matches & 36,772 & 14,556 & 13,908", lines, fixed = TRUE)),
          any(grepl("Chose to field & 16,031 & 6,604 & 5,960", lines, fixed = TRUE)),
          any(grepl("Chose to bat & 20,741 & 7,952 & 7,948", lines, fixed = TRUE)),
          any(grepl("9,893 & 19,739", readLines("tabs/balance.tex"), fixed = TRUE)),
          any(grepl("March & 28 & 8 & 4", readLines("tabs/groups.tex"), fixed = TRUE)),
          file.size(c("figs/contrasts.pdf", "figs/contrasts.png")) > 0)
