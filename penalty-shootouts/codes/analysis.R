run_study <- function(config = study_config()) {
  study_dependencies(config)
  source <- read_shootouts(config$data)
  x <- prepare_variables(source, config)
  counts <- competition_table(x, config$recent_season)
  tables <- list(data_quality = quality_summary(x),
    descriptive_statistics = descriptive_statistics(x),
    selected_matches = select_check_matches(x, config$check_matches),
    competition_counts = counts$display, competition_counts_long = counts$long,
    seasons = season_counts(x))
  models <- plots <- list()
  if (!config$checks_only) {
    binomial <- binomial_analyses(x, config)
    test <- equivalence_function(config$equivalence_engine)
    tables$binomial <- binomial
    tables$equivalence <- equivalence_analyses(binomial, config$equivalence_margins, test)
    models <- fit_model_families(x, config)
    tables$coefficients <- do.call(rbind, lapply(models, model_coefficients))
    tables$model_summary <- do.call(rbind, lapply(models, model_summary))
    tables$model_diagnostics <- do.call(rbind, lapply(models, model_diagnostics))
    tables$model_definitions <- model_definitions(models)
    tables$estimation_rows <- estimation_rows(models)
    tables$momentum_contrasts <- momentum_contrasts(models)
    tables$timing_comparisons <- timing_comparisons(models)
    histograms <- histogram_counts(x)
    for (name in names(histograms)) tables[[paste0("histogram_", name)]] <- histograms[[name]]
    stopifnot(nrow(tables$coefficients[tables$coefficients$family == "home", ]) == 216L,
      nrow(tables$momentum_contrasts) == 40L,
      nrow(tables$equivalence) == 2L * nrow(binomial))
    if (config$figures) plots <- study_figures(x, binomial, tables$seasons)
  }
  result <- list(data = x, tables = tables, models = models, plots = plots, config = config)
  print_results(result)
  if (config$write_outputs) write_results(result, config)
  invisible(result)
}
