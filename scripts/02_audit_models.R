# Independent replication of the submission's two-row regressions.
x <- as.data.frame(readRDS("data/regression_sample.rds"))
models <- list(wingame ~ wintoss, wingame ~ wintoss | teamname,
               wingame ~ wintoss | teamname + type_of_match2,
               wingame ~ wintoss | teamname + type_of_match2 + time_unit,
               wingame ~ 1 | bat_first ~ wintoss,
               wingame ~ 1 | name + type_of_match2 | bat_first ~ wintoss,
               wingame ~ 1 | name + type_of_match2 + time_unit | bat_first ~ wintoss)
fits <- lapply(models, function(f) {
  model <- fixest::feols(f, x, vcov = ~mid, fixef.rm = "none")
  stopifnot(nobs(model) == nrow(x))
  tail(fixest::coeftable(model), 1)
})
print(do.call(rbind, fits))
