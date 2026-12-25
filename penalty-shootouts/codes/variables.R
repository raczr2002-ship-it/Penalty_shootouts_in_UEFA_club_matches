positive_log <- function(x) {
  out <- rep(NA_real_, length(x)); ok <- is.finite(x) & x > 0
  out[ok] <- log(x[ok]); out
}

relative_share <- function(home, away, positive = FALSE) {
  out <- rep(NA_real_, length(home))
  ok <- is.finite(home) & is.finite(away) & home >= 0 & away >= 0 &
    is.finite(home + away) & home + away > 0
  if (positive) ok <- ok & home > 0 & away > 0
  out[ok] <- home[ok] / (home[ok] + away[ok]); out
}

prepare_variables <- function(x, config) {
  x$home_win <- ifelse(is.na(x$winner), NA_integer_,
    ifelse(x$winner == x$home_team, 1L, ifelse(x$winner == x$away_team, 0L, NA_integer_)))
  x$goals_known <- is.finite(x$home_goals) & is.finite(x$away_goals)
  x$goalless <- x$goals_known & x$home_goals == 0 & x$away_goals == 0
  x$sd1 <- x$uefa_home - x$uefa_away
  x$sd2 <- relative_share(x$uefa_home, x$uefa_away)
  x$sd3 <- positive_log(x$gk_home) - positive_log(x$gk_away)
  x$sd4 <- relative_share(x$gk_home, x$gk_away, positive = TRUE)
  x$gk_available <- is.finite(x$sd4)
  x$neutral <- ifelse(x$extended_home == 0, 1L, ifelse(x$extended_home == 1, 0L, NA_integer_))
  x$first <- ifelse(is.na(x$first_kicker), NA_integer_,
    ifelse(x$first_kicker == x$home_team, 1L, ifelse(x$first_kicker == x$away_team, 0L, NA_integer_)))
  x$goal_difference <- ifelse(x$goals_known, x$home_goals - x$away_goals, NA_real_)
  x$last_goal <- ifelse(!x$goals_known, NA_integer_, ifelse(x$goalless, 0L,
    ifelse(is.na(x$last_scorer), NA_integer_, ifelse(x$last_scorer == x$home_team, 1L,
      ifelse(x$last_scorer == x$away_team, -1L, NA_integer_)))))
  x$valid_minute <- is.finite(x$last_goal_minute) & x$last_goal_minute >= 1 &
    x$last_goal_minute <= 120 & x$last_goal_minute == floor(x$last_goal_minute)
  windows <- list(
    late5 = function(t) (t >= 86 & t <= 90) | (t >= 116 & t <= 120),
    late15 = function(t) (t >= 75 & t <= 90) | (t >= 106 & t <= 120),
    from46 = function(t) t >= 46 & t <= 120
  )
  for (name in names(windows)) {
    value <- rep(NA_integer_, nrow(x)); value[x$goalless] <- 0L
    ok <- !x$goalless & is.finite(x$last_goal) & x$valid_minute
    value[ok] <- as.integer(x$last_goal[ok] * windows[[name]](x$last_goal_minute[ok]))
    x[[name]] <- value
  }
  # Row order is preserved: the seeded Team A allocation is row-based.
  had_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  if (had_seed) old_seed <- get(".Random.seed", envir = .GlobalEnv)
  old_kind <- RNGkind()
  on.exit({
    do.call(RNGkind, as.list(old_kind))
    if (had_seed) {
      assign(".Random.seed", old_seed, envir = .GlobalEnv)
    } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
      rm(".Random.seed", envir = .GlobalEnv)
    }
  }, add = TRUE)
  RNGkind("Mersenne-Twister", "Inversion", "Rejection")
  set.seed(config$team_a_seed)
  x$a_is_home <- sample(c(TRUE, FALSE), nrow(x), replace = TRUE)
  orientation <- ifelse(x$a_is_home, 1, -1)
  x$a_win <- ifelse(x$a_is_home, x$home_win, 1 - x$home_win)
  x$a_sd1 <- orientation * x$sd1
  x$a_sd2 <- ifelse(x$a_is_home, x$sd2, 1 - x$sd2)
  x$a_sd4 <- ifelse(x$a_is_home, x$sd4, 1 - x$sd4)
  x$a_location <- ifelse(x$extended_home == 1, orientation,
                         ifelse(x$extended_home == 0, 0, NA_real_))
  x$a_first <- orientation * (2 * x$first - 1)
  x$a_goal_difference <- orientation * x$goal_difference
  x$a_last_goal <- orientation * x$last_goal
  for (name in c("sqrt_all", "sqrt_period", "inverse_all", "inverse_period")) {
    value <- rep(NA_real_, nrow(x)); value[x$goalless] <- 0
    ok <- !x$goalless & is.finite(x$a_last_goal) & x$valid_minute
    t <- x$last_goal_minute[ok]
    denominator <- if (grepl("period", name)) ifelse(t <= 90, 100 - t, 130 - t) else 130 - t
    effect <- if (grepl("^sqrt", name)) sqrt(1 / denominator) else 1 / denominator
    value[ok] <- x$a_last_goal[ok] * effect
    x[[name]] <- value
  }
  season <- suppressWarnings(as.integer(sub("^([0-9]{4}).*$", "\\1", x$season)))
  year <- suppressWarnings(as.integer(format(x$date, "%Y")))
  month <- suppressWarnings(as.integer(format(x$date, "%m")))
  x$season_start <- ifelse(is.finite(season), season, year - as.integer(month < 7))
  code <- toupper(trimws(x$competition))
  x$competition_group <- unname(c(BL = "Champions League", EL = "Europa League", EKL = "Conference League")[code])
  round <- toupper(trimws(x$round))
  x$stage <- ifelse(is.na(round), NA_character_, ifelse(round == "Q", "Qualification",
    ifelse(round == "F", "Final", "Knockout stage matches")))
  clock <- grepl("^(45|90|105|120)\\+[0-9]+$", x$last_goal_clock)
  clock[is.na(clock)] <- FALSE
  base_minute <- suppressWarnings(as.numeric(sub("\\+.*$", "", x$last_goal_clock)))
  if (any(clock & (!x$valid_minute | x$last_goal_minute != base_minute))) {
    stop("Stoppage-time text disagrees with normalized last_goal_minute.")
  }
  x
}

quality_summary <- function(x) {
  counts <- c(
    matches = nrow(x), invalid_outcome = sum(!is.finite(x$home_win)),
    invalid_first_kicker = sum(!is.finite(x$first)), invalid_location = sum(!is.finite(x$neutral)),
    unknown_scores = sum(!x$goals_known), goalless = sum(x$goalless),
    missing_uefa_pair = sum(!is.finite(x$sd2)), missing_gk_pair = sum(!x$gk_available),
    unknown_last_scorer = sum(!x$goalless & !is.finite(x$last_goal)),
    invalid_scoring_minute = sum(!x$goalless & is.finite(x$last_goal) & !x$valid_minute),
    missing_competition = sum(is.na(x$competition_group)), missing_stage = sum(is.na(x$stage)),
    missing_season = sum(!is.finite(x$season_start))
  )
  data.frame(check = names(counts), count = unname(counts), row.names = NULL)
}

select_check_matches <- function(x, n = 8L) {
  masks <- list(home_late = x$late5 == 1, away_late = x$late5 == -1,
    wider_window = abs(x$late15) == 1 & x$late5 == 0,
    second_half = abs(x$from46) == 1 & x$late15 == 0,
    early_goal = x$last_goal_minute < 46 & !x$goalless,
    goalless = x$goalless, neutral = x$neutral == 1,
    extra_time = x$last_goal_minute > 90 & x$valid_minute)
  masks <- lapply(masks, function(z) !is.na(z) & z)
  complete <- Reduce(`&`, lapply(x[c("home_win", paste0("sd", 1:4), "neutral", "first",
    "goal_difference", "last_goal", "late5", "late15", "from46")], is.finite))
  selected <- unlist(lapply(masks, function(z) {
    preferred <- which(z & complete)
    if (length(preferred)) head(preferred, 1L) else head(which(z), 1L)
  }), use.names = FALSE)
  selected <- head(unique(c(selected, which(complete), seq_len(nrow(x)))), n)
  result <- x[selected, , drop = FALSE]
  result$check_reason <- vapply(selected, function(i) paste(names(masks)[vapply(masks,
    function(z) z[i], logical(1))], collapse = "; "), character(1))
  result
}
