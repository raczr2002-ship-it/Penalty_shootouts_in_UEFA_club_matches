study_figures <- function(x, binomial, seasons) {
  theme <- ggplot2::theme_bw(base_size = 11) + ggplot2::theme(
    plot.title = ggplot2::element_text(hjust = .5),
    axis.text.x = ggplot2::element_text(angle = 25, hjust = 1))
  plots <- list()
  if (nrow(seasons)) {
    plots$seasons <- ggplot2::ggplot(seasons, ggplot2::aes(x = season)) +
      ggplot2::geom_col(ggplot2::aes(y = shootouts), fill = "lightblue", colour = "blue4") +
      ggplot2::geom_line(ggplot2::aes(y = gk_available), colour = "firebrick3") +
      ggplot2::geom_point(ggplot2::aes(y = gk_available), colour = "firebrick3") +
      ggplot2::labs(title = "Penalty shootouts by season", x = "Season starting year", y = "Matches",
        subtitle = "Red line: market values available for both goalkeepers") + theme
  }
  for (analysis in unique(binomial$analysis)) {
    d <- binomial[binomial$analysis == analysis & binomial$nobs > 0, , drop = FALSE]
    if (!nrow(d)) next
    d$scenario <- factor(d$scenario, levels = d$scenario)
    plots[[analysis]] <- ggplot2::ggplot(d, ggplot2::aes(x = scenario, y = 100 * proportion)) +
      ggplot2::geom_col(fill = "lightblue", colour = "blue4", width = .7) +
      ggplot2::geom_hline(yintercept = 50, colour = "grey45") +
      ggplot2::geom_errorbar(ggplot2::aes(ymin = 100 * reference_lower,
        ymax = 100 * reference_upper), width = .65, linetype = "dashed", colour = "firebrick3") +
      ggplot2::geom_text(ggplot2::aes(label = paste0("n=", nobs)), vjust = -.4, size = 3) +
      ggplot2::labs(title = gsub("_", " ", analysis), x = NULL,
        y = if (analysis == "last_goal_time") "Last-goal scorer winning probability (%)" else "Favourite winning probability (%)",
        caption = "Dashed bounds: 95% Clopper-Pearson intervals for a balanced reference sample, not observed-data confidence intervals.") +
      ggplot2::scale_y_continuous(limits = c(0, 100)) + theme
  }
  histogram <- function(values, breaks, title, right = TRUE) {
    values <- values[is.finite(values)]
    bins <- cut(values, breaks, right = right, include.lowest = TRUE)
    d <- data.frame(bin = factor(levels(bins), levels = levels(bins)), count = as.integer(table(bins)))
    ggplot2::ggplot(d, ggplot2::aes(x = bin, y = count)) +
      ggplot2::geom_col(fill = "lightblue", colour = "blue4") +
      ggplot2::labs(title = title, x = NULL, y = "Matches") + theme
  }
  plots$uefa_difference_histogram <- histogram(x$sd1, c(-Inf, -50, -35, -25, -15, -5, 0, 5, 15, 25, 35, 50, Inf), "UEFA coefficient difference")
  plots$uefa_share_histogram <- histogram(x$sd2, seq(0, 1, .05), "Home UEFA coefficient share", FALSE)
  plots$gk_share_histogram <- histogram(x$sd4, seq(0, 1, .05), "Home goalkeeper value share", FALSE)
  plots
}
