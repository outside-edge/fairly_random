count <- function(n) format(n, big.mark = ",", trim = TRUE)
decimal <- function(value) sprintf("%.2f", value)
ci <- function(t) sprintf("[$%.2f$, $%.2f$]", t$lower, t$upper)

write_table <- function(data, name, blocks = NULL) {
  stopifnot(!anyNA(data))
  tab <- knitr::kable(data, format = "latex", booktabs = TRUE, row.names = FALSE,
                      escape = FALSE, align = c("l", rep("r", ncol(data) - 1)), linesep = "")
  if (!is.null(blocks)) {
    stopifnot(sum(blocks) == nrow(data))
    tab <- kableExtra::pack_rows(tab, index = blocks, indent = FALSE)
  }
  writeLines(tab, file.path("tabs", paste0(name, ".tex")))
}

match_table <- function(t, labels) {
  data.frame(Group = labels, Matches = count(t$n), Wins = count(t$wins), Losses = count(t$losses),
             "Gap (pp)" = sprintf("$%.2f$", t$pp), "95\\% interval" = ci(t),
             "Bat (\\%)" = decimal(t$bat_pct), check.names = FALSE)
}

plot_contrasts <- function(d) {
  labels <- c(Evening = "Day/night minus day", DL = "Revised minus other ODI",
              Test = "Tests, wide minus close", ODI = "ODIs, wide minus close")
  stopifnot(setequal(rownames(d), names(labels)), d$lower <= d$pp, d$pp <= d$upper)
  d$comparison <- factor(labels[rownames(d)], levels = rev(labels))
  plot <- ggplot2::ggplot(d, ggplot2::aes(x = pp, y = comparison)) +
    ggplot2::geom_vline(xintercept = 0, colour = "grey40", linewidth = .4) +
    ggplot2::geom_pointrange(ggplot2::aes(xmin = lower, xmax = upper),
                             colour = "#08519C", linewidth = .55, shape = 16) +
    ggplot2::scale_x_continuous(breaks = scales::breaks_width(5)) +
    ggplot2::labs(x = "Difference in toss advantages (percentage points)", y = NULL) +
    ggplot2::theme_minimal(base_size = 11, base_family = "sans") +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank(), panel.grid.major.y = ggplot2::element_blank(),
                   axis.text = ggplot2::element_text(colour = "grey15"))
  for (ext in c("pdf", "png")) {
    ggplot2::ggsave(paste0("figs/contrasts.", ext), plot, width = 6.4, height = 2.2, dpi = 180, bg = "white")
  }
}
