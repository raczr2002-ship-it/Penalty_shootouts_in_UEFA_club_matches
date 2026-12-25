exact_binomial_row <- function(wins) {
  wins <- wins[is.finite(wins)]
  if (any(!wins %in% c(0, 1))) stop("Binomial observations must be 0 or 1.")
  n <- length(wins); count <- sum(wins)
  reference_n <- n - n %% 2
  # Plotting bounds use a balanced reference sample, not the observed wins.
  reference <- if (reference_n > 0) stats::binom.test(reference_n / 2, reference_n)$conf.int else c(NA_real_, NA_real_)
  observed <- if (n) stats::binom.test(count, n, p = .5) else NULL
  data.frame(count = count, losses = n - count, nobs = n,
    proportion = if (n) count / n else NA_real_, pvalue = if (n) observed$p.value else NA_real_,
    observed_ci_lower = if (n) observed$conf.int[1] else NA_real_,
    observed_ci_upper = if (n) observed$conf.int[2] else NA_real_,
    reference_lower = reference[1], reference_upper = reference[2], row.names = NULL)
}

binomial_analyses <- function(x, config) {
  favourite_win <- function(home_favourite) ifelse(home_favourite, x$home_win, 1 - x$home_win)
  uefa_ratio <- rep(NA_real_, nrow(x))
  ok <- is.finite(x$uefa_home) & is.finite(x$uefa_away) & x$uefa_home > 0 & x$uefa_away > 0
  uefa_ratio[ok] <- pmax(x$uefa_home[ok], x$uefa_away[ok]) / pmin(x$uefa_home[ok], x$uefa_away[ok])
  gk_ratio <- rep(NA_real_, nrow(x)); ok <- x$gk_available
  gk_ratio[ok] <- pmax(x$gk_home[ok], x$gk_away[ok]) / pmin(x$gk_home[ok], x$gk_away[ok])
  goal_sample <- is.finite(x$home_win) & !x$goalless & is.finite(x$last_goal)
  invalid <- goal_sample & !x$valid_minute
  if (any(invalid)) {
    text <- paste(sum(invalid), "scoring matches have unavailable/invalid last-goal minutes.")
    if (config$strict_goal_times) stop(text, " Correct the CSV or disable strict_goal_times explicitly.")
    warning(text, " Excluded from timing-based binomial analyses only.")
  }
  definitions <- list(
    uefa_difference = list(value = abs(x$sd1), wins = favourite_win(x$uefa_home > x$uefa_away),
      thresholds = config$uefa_difference_thresholds, label = "Club coefficient difference > ", op = ">"),
    uefa_ratio = list(value = uefa_ratio, wins = favourite_win(x$uefa_home > x$uefa_away),
      thresholds = config$uefa_ratio_thresholds, label = "Club coefficient ratio > ", op = ">"),
    gk_ratio = list(value = gk_ratio, wins = favourite_win(x$gk_home > x$gk_away),
      thresholds = config$gk_ratio_thresholds, label = "GK market-value ratio > ", op = ">"),
    last_goal_time = list(value = ifelse(goal_sample & x$valid_minute, x$last_goal_minute, NA_real_),
      wins = as.integer(x$last_scorer == x$winner), thresholds = config$goal_time_thresholds,
      label = "Last goal >= ", op = ">="),
    gk_log_difference = list(value = abs(x$sd3), wins = favourite_win(x$gk_home > x$gk_away),
      thresholds = config$gk_log_thresholds, label = "GK MV log diff > ", op = ">")
  )
  do.call(rbind, lapply(names(definitions), function(name) {
    d <- definitions[[name]]
    do.call(rbind, lapply(d$thresholds, function(threshold) {
      selected <- is.finite(d$value) & is.finite(d$wins) &
        (if (d$op == ">") d$value > threshold else d$value >= threshold)
      cbind(data.frame(analysis = name, scenario = paste0(d$label, threshold), threshold = threshold),
            exact_binomial_row(d$wins[selected]))
    }))
  }))
}

equivalence_function <- function(engine = "r") {
  if (!identical(engine, "r")) stop("This project uses the native R exact-binomial backend. Set equivalence_engine = 'r'.")
  fun <- function(count, nobs, low, upp) {
    stopifnot(length(count) == 1L, length(nobs) == 1L, is.finite(count), is.finite(nobs),
      count >= 0, nobs >= count, count == floor(count), nobs == floor(nobs),
      length(low) == 1L, length(upp) == 1L,
      is.finite(low), is.finite(upp), low > 0, upp < 1, low < upp)
    if (!nobs) return(c(pvalue = NA_real_, pval_low = NA_real_, pval_upp = NA_real_))
    p_low <- stats::binom.test(count, nobs, p = low, alternative = "greater")$p.value
    p_upp <- stats::binom.test(count, nobs, p = upp, alternative = "less")$p.value
    c(pvalue = max(p_low, p_upp), pval_low = p_low, pval_upp = p_upp)
  }
  attr(fun, "engine") <- "r"
  attr(fun, "version") <- as.character(getRversion())
  fun
}

equivalence_analyses <- function(binomial, margins, test) {
  do.call(rbind, lapply(seq_len(nrow(binomial)), function(i) {
    do.call(rbind, lapply(margins, function(margin) {
      low <- .5 - margin; upp <- .5 + margin
      value <- test(binomial$count[i], binomial$nobs[i], low, upp)
      data.frame(analysis = binomial$analysis[i], scenario = binomial$scenario[i],
        threshold = binomial$threshold[i], count = binomial$count[i], nobs = binomial$nobs[i], margin = margin,
        low = low, upp = upp, pvalue = unname(value[1]), pval_low = unname(value[2]),
        pval_upp = unname(value[3]), equivalent_005 = unname(value[1]) < .05,
        equivalent_001 = unname(value[1]) < .01, engine = attr(test, "engine"),
        software_version = attr(test, "version"), row.names = NULL)
    }))
  }))
}
