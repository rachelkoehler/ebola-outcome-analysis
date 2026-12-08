# 4 ways to estimate CFR from patient-level data + bootstrap
# all return the same 1-row format so they stack: estimator | estimate | lower | upper
# event: 0 = censored/unresolved, 1 = death, 2 = recovery

#' Crude CFR from a patient-level cohort
#'
#' Deaths / all cases. Unresolved count as survivors.
#'
#' @param d Output of [simulate_cohort()] (needs an `event` column).
#' @param conf Confidence level.
#' @return One-row tibble: `estimator`, `estimate`, `lower`, `upper`.
#' @noRd
est_crude <- function(d, conf = 0.95) {
  x <- sum(d$event == 1)
  n <- nrow(d) # everyone, resolved or not
  ci <- wilson_ci(x, n, conf)
  tibble::tibble(estimator = "Crude (D / C)", estimate = x / n,
                 lower = ci$lower, upper = ci$upper)
}

#' CFR among patients with a documented outcome
#'
#' @inheritParams est_crude
#' @noRd
est_resolved <- function(d, conf = 0.95) {
  x <- sum(d$event == 1)
  n <- sum(d$event %in% 1:2) # only ppl who died or recovered
  ci <- wilson_ci(x, n, conf)
  tibble::tibble(estimator = "Resolved (D / (D + R))", estimate = x / n,
                 lower = ci$lower, upper = ci$upper)
}

#' Competing-risks (Aalen-Johansen) cumulative incidence of death
#'
#' Death and recovery compete, unresolved = censored. Works if censoring
#' isn't related to outcome.
#'
#' @inheritParams est_crude
#' @param horizon Days after notification to read off the death curve.
#' @noRd
est_aalen_johansen <- function(d, horizon = 60, conf = 0.95) {
  # you either die or recover, not both. unresolved ppl are censored -
  # we use the time we DID see them instead of tossing them or assuming they lived
  # giving Surv() a factor event makes survfit do the multi-state / AJ thing
  ev <- factor(d$event, levels = 0:2, labels = c("censored", "death", "recovery"))
  fit <- survival::survfit(survival::Surv(d$time, ev) ~ 1, conf.int = conf)

  # 60 days is way past basically all deaths so this ~ final CFR
  s <- summary(fit, times = horizon, extend = TRUE)
  j <- which(fit$states == "death")
  est <- unname(s$pstate[1, j]) # unname or testthat complains
  se <- unname(s$std.err[1, j])

  z <- stats::qnorm(1 - (1 - conf) / 2)
  tibble::tibble(estimator = "Competing risks (Aalen-Johansen)", estimate = est,
                 lower = max(0, est - z * se), upper = min(1, est + z * se))
}

#' Multiple imputation of unresolved outcomes
#'
#' Outcome = NA for unresolved, impute w/ logistic regression on province,
#' age, health-worker status, days since notification, pool w/ Rubin's rules.
#' Only valid if missing at random given those.
#'
#' @inheritParams est_crude
#' @param m Number of imputations.
#' @param analysis_date For days since notification.
#' @noRd
est_multiple_imputation <- function(d, m = 10, conf = 0.95,
                                    analysis_date = max(d$notif_date)) {
  dat <- data.frame(
    death = factor(ifelse(d$event == 0, NA, ifelse(d$event == 1, "yes", "no")),
                   levels = c("no", "yes")),
    province = d$province, age_group = d$age_group, hcw = d$hcw,
    days_since_notif = as.numeric(analysis_date - d$notif_date)
  )
  # logreg for death, "" = don't impute (just use as predictor)
  meth <- c(death = "logreg", province = "", age_group = "", hcw = "",
            days_since_notif = "")
  # only 1 column missing so maxit = 1 is fine
  imp <- mice::mice(dat, m = m, method = meth, maxit = 1, printFlag = FALSE)

  # CFR in each imputed dataset, then pool
  n <- nrow(dat)
  q <- vapply(seq_len(m), function(i) mean(mice::complete(imp, i)$death == "yes"), numeric(1))
  u <- q * (1 - q) / n
  pooled <- rubin_pool(q, u, conf)
  tibble::tibble(estimator = "Multiple imputation (mice)", estimate = pooled$estimate,
                 lower = max(0, pooled$lower), upper = min(1, pooled$upper))
}

#' Pool estimates with Rubin's rules
#'
#' @param q Estimates from each imputed dataset.
#' @param u Within-imputation variances.
#' @param conf Confidence level.
#' @return List: `estimate`, `se`, `df`, `lower`, `upper`.
#' @noRd
rubin_pool <- function(q, u, conf = 0.95) {
  m <- length(q)
  qbar <- mean(q)
  ubar <- mean(u)              # within
  b <- stats::var(q)           # between
  tot <- ubar + (1 + 1 / m) * b
  # if every imputation agrees (b = 0) just use normal
  df <- if (b > 0) (m - 1) * (1 + ubar / ((1 + 1 / m) * b))^2 else Inf
  tq <- stats::qt(1 - (1 - conf) / 2, df)
  list(estimate = qbar, se = sqrt(tot), df = df,
       lower = qbar - tq * sqrt(tot), upper = qbar + tq * sqrt(tot))
}

#' Apply every estimator to one cohort
#'
#' @param d Output of [simulate_cohort()] (needs an `event` column).
#' @param analysis_date Date of analysis (used by the imputation model).
#' @param horizon Days of follow-up for the survival estimate.
#' @param m Number of imputations.
#' @return Tibble, one row per estimator: `estimator`, `estimate`, `lower`, `upper`.
#' @export
estimate_all <- function(d, analysis_date = max(d$notif_date), horizon = 60, m = 10) {
  dplyr::bind_rows(
    est_crude(d),
    est_resolved(d),
    est_aalen_johansen(d, horizon = horizon),
    est_multiple_imputation(d, m = m, analysis_date = analysis_date)
  )
}

#' Bootstrap confidence intervals for CFR estimators
#'
#' Resample patients with replacement.
#'
#' @param d Output of [simulate_cohort()] (needs an `event` column).
#' @param conf Confidence level.
#' @param R Number of bootstrap reps.
#' @param horizon Days of follow-up for the survival estimate.
#' @param seed Optional seed.
#' @return Tibble: `estimator`, `estimate`, `perc_lower`, `perc_upper`,
#'   `bca_lower`, `bca_upper`, `boot_se`.
#' @export
bootstrap_cfr <- function(d, R = 1000, horizon = 60, conf = 0.95, seed = NULL) {
  if (!is.null(seed)) set.seed(seed)

  # boot() hands this the data + resampled row numbers. do all 3 at once
  stat <- function(data, idx) {
    s <- data[idx, ]
    c(crude = mean(s$event == 1),
      resolved = sum(s$event == 1) / sum(s$event %in% 1:2),
      aj = est_aalen_johansen(s, horizon = horizon)$estimate)
  }
  b <- boot::boot(d, stat, R = R)

  labels <- c("Crude (D / C)", "Resolved (D / (D + R))", "Competing risks (Aalen-Johansen)")
  purrr::map_dfr(seq_along(labels), function(i) {
    perc <- boot::boot.ci(b, conf = conf, type = "perc", index = i)$percent
    # BCa breaks if R isn't way bigger than n, so just NA it
    bca <- tryCatch(boot::boot.ci(b, conf = conf, type = "bca", index = i)$bca,
                    error = function(e) rep(NA_real_, 5))
    # limits are in spots 4 and 5 of boot.ci output
    tibble::tibble(estimator = labels[i], estimate = b$t0[i],
                   perc_lower = perc[4], perc_upper = perc[5],
                   bca_lower = bca[4], bca_upper = bca[5],
                   boot_se = stats::sd(b$t[, i]))
  })
}
