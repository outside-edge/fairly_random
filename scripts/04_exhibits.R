source("R/estimates.R")
source("R/paper.R")
dir.create("tabs", showWarnings = FALSE)
dir.create("figs", showWarnings = FALSE)
x <- readRDS("data/derived/matches.rds")
excluded <- readRDS("data/derived/exclusions.rds")
dates <- readRDS("data/derived/date_review.rds")
results <- readRDS("data/derived/results.rds")
models <- adjusted_estimates(x)
stopifnot(abs(models[1, 1] - results$estimates["All", "pp"]) < 1e-8)
print(models)
saveRDS(models, "data/derived/adjusted.rds")
toss <- readRDS("data/derived/toss_review.rds")
values <- paper_values(x, excluded, dates, toss, results, models)
history <- read.csv("tabs/assignment_history.csv")
stopifnot(history$Retained[1] == nrow(x), history$Net[1] == sum(x$margin))
values <- c(
  values,
  WithInvalidLow = decimal(history$Low[1]),
  WithInvalidHigh = decimal(history$High[1])
)
writeLines(
  sprintf("\\newcommand{\\%s}{%s}", names(values), values),
  "tabs/results.tex"
)

tables <- paper_tables(x, results)
for (name in names(tables)) {
  writeLines(tables[[name]], file.path("tabs", paste0(name, ".tex")))
}
plot <- plot_contrasts(results$contrasts)
for (ext in c("pdf", "png")) {
  ggplot2::ggsave(
    paste0("figs/contrasts.", ext),
    plot,
    width = 6.4,
    height = 2.2,
    dpi = 180,
    bg = "white"
  )
}
