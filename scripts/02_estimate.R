source("R/audit.R")
source("R/balance.R")
source("R/estimates.R")
x <- readRDS("data/derived/matches.rds")
results <- estimate_matches(x)
set.seed(481)
draws <- 4999L
results$balance <- as.data.frame(balance_tests(x, draws))
results$draws <- draws
saveRDS(results, "data/derived/results.rds")
print(results)
