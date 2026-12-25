study_config <- function() {
  list(
    data = "data/shootouts.csv",
    output = "outputs",
    team_a_seed = 20260802L,
    include_team_a = TRUE,
    figures = TRUE,
    write_outputs = TRUE,
    strict_goal_times = TRUE,
    equivalence_engine = "statsmodels",
    equivalence_margins = c(0.02, 0.05),
    uefa_difference_thresholds = c(0, 5, 10, 15, 25),
    uefa_ratio_thresholds = c(1, 1.5, 2, 3, 4),
    gk_ratio_thresholds = c(1, 1.5, 2, 3, 5),
    gk_log_thresholds = c(0, 0.4, 0.8, 1.2, 1.7),
    goal_time_thresholds = c(1L, 46L, 75L, 90L, 106L),
    recent_season = 2020L,
    check_matches = 8L,
    checks_only = FALSE
  )
}

study_dependencies <- function(config) {
  packages <- if (config$checks_only) character() else "sandwich"
  if (!config$checks_only && config$figures) packages <- c(packages, "ggplot2")
  if (!config$checks_only && config$equivalence_engine == "statsmodels") {
    packages <- c(packages, "reticulate")
  }
  absent <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
  if (length(absent)) stop("Missing packages: ", paste(absent, collapse = ", "),
                           ". Run Rscript scripts/install.R.", call. = FALSE)
}
