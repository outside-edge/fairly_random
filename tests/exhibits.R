x <- readRDS("data/derived/matches.rds")
a <- readRDS("data/derived/results.rds")$estimates
for (name in c("Bat", "Field")) {
  matches <- x[x$bat == (name == "Bat"), ]
  stopifnot(a[name, "wins"] == sum(matches$win_game == matches$win_toss),
            a[name, "losses"] == sum(matches$win_game != 0 & matches$win_game != matches$win_toss))
}
lines <- readLines("tabs/outcomes.tex")
stopifnot(any(grepl("All matches & 36,693 & 14,536 & 13,884", lines, fixed = TRUE)),
          any(grepl("Chose to field & 15,993 & 6,591 & 5,952", lines, fixed = TRUE)),
          any(grepl("Chose to bat & 20,700 & 7,945 & 7,932", lines, fixed = TRUE)),
          any(grepl("9,866 & 19,696", readLines("tabs/balance.tex"), fixed = TRUE)),
          any(grepl("March & 28 & 8 & 4", readLines("tabs/groups.tex"), fixed = TRUE)),
          file.size(c("figs/contrasts.pdf", "figs/contrasts.png")) > 0)
