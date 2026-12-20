x <- readRDS("data/derived/matches.rds")
a <- readRDS("data/derived/results.rds")$estimates
for (name in c("Bat", "Field")) {
  matches <- x[x$bat == (name == "Bat"), ]
  stopifnot(a[name, "wins"] == sum(matches$win_game == matches$win_toss),
            a[name, "losses"] == sum(matches$win_game != 0 & matches$win_game != matches$win_toss))
}
lines <- readLines("tabs/outcomes.tex")
stopifnot(any(grepl("All matches & 36,752 & 14,552 & 13,901", lines, fixed = TRUE)),
          any(grepl("Chose to field & 16,021 & 6,601 & 5,958", lines, fixed = TRUE)),
          any(grepl("Chose to bat & 20,731 & 7,951 & 7,943", lines, fixed = TRUE)),
          any(grepl("9,888 & 19,729", readLines("tabs/balance.tex"), fixed = TRUE)),
          any(grepl("March & 28 & 8 & 4", readLines("tabs/groups.tex"), fixed = TRUE)),
          file.size(c("figs/contrasts.pdf", "figs/contrasts.png")) > 0)
