model_specifications <- function(include_team_a = TRUE) {
  out <- list(); k <- 0L
  for (period in 0:3) for (strength in 1:4) {
    extra <- if (period == 0) character() else c("late5", "late15", "from46")[period]
    predictors <- c(paste0("sd", strength), "neutral", "first", "goal_difference", "last_goal", extra)
    k <- k + 1L
    out[[k]] <- list(family = "home", model = paste0("M", 4L * period + strength),
      outcome = "home_win", predictors = predictors, strength = paste0("SD(", strength, ")"),
      momentum = if (period == 0) "last_goal" else extra,
      baseline = paste0("M", strength), timing = extra)
  }
  if (include_team_a) {
    settings <- list(C = c("sqrt_all", "sqrt_period"), A = c("inverse_all", "inverse_period", "a_last_goal"))
    for (prefix in names(settings)) {
      index <- 0L
      for (momentum in settings[[prefix]]) for (strength in c("a_sd1", "a_sd2", "a_sd4")) {
        index <- index + 1L; k <- k + 1L
        out[[k]] <- list(family = "team-a", model = paste0(prefix, index), outcome = "a_win",
          predictors = c(strength, momentum, "a_location", "a_first", "a_goal_difference"),
          strength = strength, momentum = momentum, baseline = NA_character_, timing = character())
      }
    }
  }
  out
}

term_labels <- function() {
  c("(Intercept)" = "Constant", sd1 = "UEFA coefficient difference", sd2 = "UEFA coefficient share",
    sd3 = "GK log market-value difference", sd4 = "GK market-value share", neutral = "Neutral venue",
    first = "Home team kicks first", goal_difference = "Home goal difference", last_goal = "Signed last-goal identity",
    late5 = "Signed last goal in 86-90 or 116-120", late15 = "Signed last goal in 75-90 or 106-120",
    from46 = "Signed last goal from minute 46", a_sd1 = "Team A UEFA coefficient difference",
    a_sd2 = "Team A UEFA coefficient share", a_sd4 = "Team A GK market-value share",
    a_location = "Signed Team A location", a_first = "Signed Team A first mover",
    a_goal_difference = "Team A goal difference", a_last_goal = "Team A signed last-goal identity",
    sqrt_all = "Signed sqrt(1 / (130 - t))", sqrt_period = "Signed period-specific square-root momentum",
    inverse_all = "Signed 1 / (130 - t)", inverse_period = "Signed period-specific inverse momentum")
}

fit_study_model <- function(x, spec, estimator) {
  required <- c(spec$outcome, spec$predictors)
  keep <- Reduce(`&`, lapply(x[required], is.finite))
  sample <- x[keep, , drop = FALSE]
  if (!nrow(sample) || length(unique(sample[[spec$outcome]])) < 2L) {
    stop(spec$model, ": insufficient observations or outcome variation.")
  }
  formula <- stats::reformulate(spec$predictors, response = spec$outcome)
  if (estimator == "logit") {
    fit <- stats::glm(formula, data = sample, family = stats::binomial(), na.action = stats::na.fail)
    V <- stats::vcov(fit, complete = FALSE)
  } else {
    fit <- stats::lm(formula, data = sample, na.action = stats::na.fail)
    if (stats::df.residual(fit) <= 0) stop(spec$model, ": no residual degrees of freedom.")
    V <- sandwich::vcovHC(fit, type = "HC1")
  }
  list(fit = fit, covariance = V, sample = sample, spec = spec, estimator = estimator)
}

model_coefficients <- function(record) {
  fit <- record$fit; V <- record$covariance; b <- stats::coef(fit)
  se <- rep(NA_real_, length(b)); names(se) <- names(b)
  if (length(V)) se[rownames(V)] <- sqrt(pmax(0, diag(V)))
  z <- b / se; z[!is.finite(z)] <- NA_real_
  p <- 2 * stats::pnorm(-abs(z)); critical <- stats::qnorm(.975)
  labels <- unname(term_labels()[names(b)]); labels[is.na(labels)] <- names(b)[is.na(labels)]
  data.frame(family = record$spec$family, model = record$spec$model,
    estimator = record$estimator, term = labels, variable = names(b), estimate = unname(b),
    std.error = unname(se), statistic = unname(z), p.value = unname(p),
    conf.low = unname(b - critical * se), conf.high = unname(b + critical * se),
    odds_ratio = if (record$estimator == "logit") unname(exp(b)) else NA_real_,
    estimate_pp = if (record$estimator == "ols") 100 * unname(b) else NA_real_,
    covariance = if (record$estimator == "ols") "HC1" else "model-based",
    inference = "normal", row.names = NULL)
}

model_summary <- function(record) {
  fit <- record$fit; ols <- record$estimator == "ols"
  sm <- if (ols) summary(fit) else NULL
  data.frame(family = record$spec$family, model = record$spec$model, estimator = record$estimator,
    nobs = stats::nobs(fit), AIC = stats::AIC(fit), BIC = stats::BIC(fit),
    logLik = as.numeric(stats::logLik(fit)), deviance = stats::deviance(fit),
    df.residual = stats::df.residual(fit), R_squared = if (ols) sm$r.squared else NA_real_,
    adjusted_R_squared = if (ols) sm$adj.r.squared else NA_real_,
    RMSE = if (ols) sqrt(mean(stats::residuals(fit)^2)) else NA_real_,
    likelihood = if (ols) "Gaussian working likelihood" else "Bernoulli", row.names = NULL)
}

model_diagnostics <- function(record) {
  fit <- record$fit; b <- stats::coef(fit); prediction <- stats::fitted(fit)
  data.frame(family = record$spec$family, model = record$spec$model, estimator = record$estimator,
    converged = if (record$estimator == "logit") isTRUE(fit$converged) else TRUE,
    rank_deficient = fit$rank < ncol(stats::model.matrix(fit)),
    aliased_terms = paste(names(b)[is.na(b)], collapse = "; "),
    nonfinite_covariance = any(!is.finite(record$covariance)),
    min_fitted = min(prediction), max_fitted = max(prediction),
    fitted_below_zero = sum(prediction < 0), fitted_above_one = sum(prediction > 1),
    near_boundary = if (record$estimator == "logit") sum(prediction < 1e-6 | prediction > 1 - 1e-6) else NA_integer_,
    row.names = NULL)
}

fit_model_families <- function(x, config) {
  specs <- model_specifications(config$include_team_a)
  models <- list()
  for (spec in specs) {
    estimators <- if (spec$family == "home") c("logit", "ols") else "logit"
    for (estimator in estimators) {
      key <- paste(spec$family, estimator, spec$model, sep = ":")
      models[[key]] <- fit_study_model(x, spec, estimator)
    }
  }
  models
}

model_definitions <- function(models) {
  do.call(rbind, lapply(models, function(r) data.frame(
    family = r$spec$family, model = r$spec$model, estimator = r$estimator,
    strength = r$spec$strength, momentum = r$spec$momentum,
    formula = paste(deparse(stats::formula(r$fit)), collapse = " "), row.names = NULL)))
}

estimation_rows <- function(models) {
  do.call(rbind, lapply(models, function(r) data.frame(family = r$spec$family,
    model = r$spec$model, estimator = r$estimator,
    match_id = r$sample$match_id, source_row = r$sample$source_row, row.names = NULL)))
}

linear_momentum_contrast <- function(record, weights, label) {
  b <- stats::coef(record$fit); V <- record$covariance
  terms <- names(weights)[weights != 0]
  valid <- all(terms %in% names(b)) && all(is.finite(b[terms])) && all(terms %in% rownames(V))
  estimate <- se <- NA_real_
  if (valid) {
    estimate <- sum(weights[terms] * b[terms])
    variance <- as.numeric(t(weights[terms]) %*% V[terms, terms, drop = FALSE] %*% weights[terms])
    if (is.finite(variance) && variance >= -1e-12) se <- sqrt(max(0, variance))
  }
  z <- if (is.finite(se) && se > 0) estimate / se else NA_real_
  data.frame(model = record$spec$model, contrast = label, estimate = estimate, std.error = se,
    statistic = z, p.value = 2 * stats::pnorm(-abs(z)),
    conf.low = estimate - stats::qnorm(.975) * se, conf.high = estimate + stats::qnorm(.975) * se,
    estimate_pp = 100 * estimate, row.names = NULL)
}

momentum_contrasts <- function(models) {
  selected <- Filter(function(r) r$estimator == "ols" && r$spec$family == "home", models)
  do.call(rbind, lapply(selected, function(r) {
    if (!length(r$spec$timing)) {
      return(linear_momentum_contrast(r, c(last_goal = 2), "Home versus away last scorer"))
    }
    timing <- r$spec$timing
    rbind(
      linear_momentum_contrast(r, c(last_goal = 2), "Home versus away last scorer outside window"),
      linear_momentum_contrast(r, c(last_goal = 2, stats::setNames(2, timing)), "Home versus away last scorer inside window"),
      linear_momentum_contrast(r, stats::setNames(2, timing), "Additional inside-versus-outside contrast")
    )
  }))
}

timing_comparisons <- function(models) {
  selected <- Filter(function(r) r$spec$family == "home" && length(r$spec$timing) > 0, models)
  do.call(rbind, lapply(selected, function(r) {
    baseline <- r$spec; baseline$predictors <- setdiff(baseline$predictors, baseline$timing)
    base <- fit_study_model(r$sample, baseline, r$estimator)
    coefficient <- model_coefficients(r)
    term <- coefficient[coefficient$variable == r$spec$timing, , drop = FALSE]
    added_df <- r$fit$rank - base$fit$rank
    lr <- lr_p <- NA_real_
    if (r$estimator == "logit" && added_df == 1 && isTRUE(r$fit$converged) && isTRUE(base$fit$converged)) {
      lr <- max(0, stats::deviance(base$fit) - stats::deviance(r$fit))
      lr_p <- stats::pchisq(lr, 1, lower.tail = FALSE)
    }
    data.frame(model = r$spec$model, baseline_model = r$spec$baseline, estimator = r$estimator,
      nobs = stats::nobs(r$fit), added_df = added_df,
      baseline_AIC_same_sample = stats::AIC(base$fit), extended_AIC = stats::AIC(r$fit),
      delta_AIC = stats::AIC(r$fit) - stats::AIC(base$fit),
      timing_estimate = term$estimate, timing_std_error = term$std.error, timing_pvalue = term$p.value,
      LR_statistic = lr, LR_pvalue = lr_p, row.names = NULL)
  }))
}
