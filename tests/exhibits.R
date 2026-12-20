x <- readRDS("data/derived/matches.rds")
a <- readRDS("data/derived/results.rds")$estimates
for (name in c("Bat", "Field")) {
  matches <- x[x$bat == (name == "Bat"), ]
  stopifnot(
    a[name, "wins"] == sum(matches$win_game == matches$win_toss),
    a[name, "losses"] ==
      sum(matches$win_game != 0 & matches$win_game != matches$win_toss)
  )
}
lines <- readLines("tabs/outcomes.tex")
stopifnot(
  any(grepl("All matches & 36,788 & 14,564 & 13,915", lines, fixed = TRUE)),
  any(grepl("Chose to field & 16,039 & 6,608 & 5,964", lines, fixed = TRUE)),
  any(grepl("Chose to bat & 20,749 & 7,956 & 7,951", lines, fixed = TRUE)),
  any(grepl("9,897 & 19,751", readLines("tabs/balance.tex"), fixed = TRUE)),
  any(grepl("March & 28 & 8 & 4", readLines("tabs/groups.tex"), fixed = TRUE)),
  file.size(c("figs/contrasts.pdf", "figs/contrasts.png")) > 0
)
missing <- readLines("tabs/missing.md")
stopifnot(
  any(grepl("36,788|36788", missing)),
  any(grepl("1,187|1187", missing))
)
