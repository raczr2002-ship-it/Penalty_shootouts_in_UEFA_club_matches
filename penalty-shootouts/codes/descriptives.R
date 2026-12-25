descriptive_statistics <- function(x) {
  variables <- c(Winner = "home_win", "SD(1)" = "sd1", "SD(2)" = "sd2", "SD(3)" = "sd3",
    "SD(4)" = "sd4", "Last goal signed" = "last_goal", "Neutral field" = "neutral",
    "First mover" = "first", "Goal diff" = "goal_difference", "Last 5 minutes" = "late5",
    "Last 15 minutes" = "late15", "From minute 46" = "from46")
  source <- x[is.finite(x$home_win), , drop = FALSE]
  do.call(rbind, lapply(names(variables), function(label) {
    values <- source[[variables[label]]]; values <- values[is.finite(values)]
    n <- length(values)
    data.frame(variable = label, n = n, missing = nrow(source) - n,
      mean = if (n) mean(values) else NA_real_, median = if (n) median(values) else NA_real_,
      sd = if (n > 1) stats::sd(values) else NA_real_, min = if (n) min(values) else NA_real_,
      max = if (n) max(values) else NA_real_, row.names = NULL)
  }))
}

competition_table <- function(x, recent_season = 2020L) {
  competitions <- c("Champions League", "Europa League", "Conference League")
  stages <- c("Qualification", "Knockout stage matches", "Final")
  grid <- expand.grid(stage = stages, competition = competitions, stringsAsFactors = FALSE)
  grid$total <- grid$recent <- 0L
  for (i in seq_len(nrow(grid))) {
    ok <- !is.na(x$stage) & !is.na(x$competition_group) &
      x$stage == grid$stage[i] & x$competition_group == grid$competition[i]
    grid$total[i] <- sum(ok)
    grid$recent[i] <- sum(ok & is.finite(x$season_start) & x$season_start >= recent_season)
  }
  result <- data.frame(stage = c(stages, "Total"), stringsAsFactors = FALSE)
  for (competition in c(competitions, "Total")) {
    result[[competition]] <- vapply(c(stages, "Total"), function(stage) {
      ok <- rep(TRUE, nrow(grid))
      if (competition != "Total") ok <- ok & grid$competition == competition
      if (stage != "Total") ok <- ok & grid$stage == stage
      sprintf("%d (%d)", sum(grid$total[ok]), sum(grid$recent[ok]))
    }, character(1))
  }
  list(long = grid, display = result)
}

season_counts <- function(x) {
  years <- sort(unique(x$season_start[is.finite(x$season_start)]))
  if (!length(years)) return(data.frame(season = integer(), shootouts = integer(), gk_available = integer()))
  years <- seq.int(min(years), max(years))
  data.frame(season = years,
    shootouts = vapply(years, function(y) sum(x$season_start == y, na.rm = TRUE), integer(1)),
    gk_available = vapply(years, function(y) sum(x$season_start == y & x$gk_available, na.rm = TRUE), integer(1)))
}

histogram_counts <- function(x) {
  bins <- function(values, breaks, right) {
    values <- values[is.finite(values)]
    factor <- cut(values, breaks, right = right, include.lowest = TRUE)
    data.frame(lower = head(breaks, -1L), upper = tail(breaks, -1L),
               count = as.integer(table(factor)), right_closed = right)
  }
  list(
    uefa_difference = bins(x$sd1, c(-Inf, -50, -35, -25, -15, -5, 0, 5, 15, 25, 35, 50, Inf), TRUE),
    uefa_share = bins(x$sd2, seq(0, 1, .05), FALSE),
    gk_share = bins(x$sd4, seq(0, 1, .05), FALSE),
    goal_minute = data.frame(minute = 1:120,
      count = tabulate(as.integer(x$last_goal_minute[!x$goalless & x$valid_minute & is.finite(x$last_goal)]), nbins = 120))
  )
}
