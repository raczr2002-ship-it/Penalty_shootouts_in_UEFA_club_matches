write_results <- function(result, config) {
  dir.create(config$output, recursive = TRUE, showWarnings = FALSE)
  tables <- file.path(config$output, "tables")
  dir.create(tables, recursive = TRUE, showWarnings = FALSE)
  for (name in names(result$tables)) {
    # CSV exports are unrounded and use UTF-8; empty fields represent missing values.
    path <- file.path(tables, paste0(gsub("_", "-", name), ".csv"))
    utils::write.csv(result$tables[[name]], path, row.names = FALSE, na = "", fileEncoding = "UTF-8")
  }
  if (length(result$plots)) {
    directory <- file.path(config$output, "figures")
    dir.create(directory, recursive = TRUE, showWarnings = FALSE)
    for (name in names(result$plots)) {
      ggplot2::ggsave(file.path(directory, paste0(gsub("_", "-", name), ".png")),
        result$plots[[name]], width = 10, height = 5.5, dpi = 300)
    }
  }
  capture.output(utils::sessionInfo(), file = file.path(config$output, "session-info.txt"))
  record <- c(data = normalizePath(config$data, mustWork = TRUE),
    input_md5 = unname(tools::md5sum(config$data)), team_a_seed = config$team_a_seed,
    equivalence_engine = config$equivalence_engine,
    include_team_a = config$include_team_a, strict_goal_times = config$strict_goal_times,
    gk_log_thresholds = paste(config$gk_log_thresholds, collapse = ","),
    equivalence_margins = paste(config$equivalence_margins, collapse = ","))
  utils::write.csv(data.frame(setting = names(record), value = unname(record)),
    file.path(config$output, "run-settings.csv"), row.names = FALSE)
}

print_results <- function(result) {
  cat("\nData checks\n"); print(result$tables$data_quality, row.names = FALSE)
  cat("\nDescriptive statistics\n"); print(result$tables$descriptive_statistics, row.names = FALSE, digits = 4)
  if (!is.null(result$tables$competition_counts)) {
    cat("\nCompetition counts: total (recent period)\n")
    print(result$tables$competition_counts, row.names = FALSE)
  }
  if (!is.null(result$tables$binomial)) {
    cat("\nExact binomial tests\n")
    print(result$tables$binomial[c("analysis", "scenario", "count", "nobs", "proportion", "pvalue")], row.names = FALSE, digits = 5)
    cat("\nExact equivalence tests\n")
    print(result$tables$equivalence[c("analysis", "scenario", "margin", "pvalue")], row.names = FALSE, digits = 5)
    cat("\nModel fit\n"); print(result$tables$model_summary, row.names = FALSE, digits = 5)
    cat("\nHome-oriented model coefficients (first 12 rows)\n")
    print(head(subset(result$tables$coefficients, family == "home"), 12), row.names = FALSE, digits = 5)
    diagnostic <- result$tables$model_diagnostics
    flagged <- !diagnostic$converged | diagnostic$rank_deficient | diagnostic$nonfinite_covariance
    if (any(flagged)) {
      cat("\nModels requiring diagnostic review\n"); print(diagnostic[flagged, ], row.names = FALSE)
    }
  }
  if (interactive()) for (plot in result$plots) print(plot)
  invisible(result)
}
