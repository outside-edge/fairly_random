stages <- list.files("scripts", pattern = "[.]R$")
stopifnot(identical(substr(stages, 1, 3), sprintf("%02d_", seq_len(5))))
for (file in list.files("R", pattern = "[.]R$", full.names = TRUE)) {
  for (expr in parse(file)) {
    stopifnot(
      is.call(expr),
      identical(expr[[1]], as.name("<-")),
      is.call(expr[[3]]),
      identical(expr[[3]][[1]], as.name("function"))
    )
  }
}
for (file in list.files(
  "scripts",
  pattern = "[.]R$",
  full.names = TRUE,
  recursive = TRUE
)) {
  parse(file)
}
