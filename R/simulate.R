# fake patient-level data so we can test estimators against a known answer
# WHO only gives totals. everything here is SIMULATED, only the case curve shape is real

#' Simulate a synthetic patient cohort calibrated to the WHO case curve
#'
#' Patients show up following the real WHO cumulative case curve, then each gets
#' a true outcome, time to outcome, reporting delay, and maybe gets lost to follow-up.
#' **All synthetic.**
#'
#' @param n Number of patients.
#' @param analysis_date Date the analyst looks at the data.
#' @param snapshots Output of [read_who_snapshots()], for the case curve.
#' @param target_cfr True overall probability of death.
#' @param missing_mechanism `"none"`, `"MCAR"`, `"MAR"` or `"MNAR"`:
#'   * `MCAR`: everyone has probability `p_lost` of being flagged; flagged
#'     people drop out on a random day 0-30, unrelated to outcome.
#'   * `MAR`: loss depends on province (higher in Nord-Kivu, think insecurity).
#'   * `MNAR`: loss depends on the outcome itself (survivors lost 4x as often,
#'     e.g. discharges never written down).
#' @param p_lost Average probability of loss to follow-up.
#' @param mean_time_death,mean_time_recovery Mean days notification -> death / recovery.
#' @param mean_delay_death,mean_delay_recovery Mean days outcome -> shows up in reports.
#' @param outbreak_start Date cumulative cases = 0.
#' @param seed Optional seed.
#' @return Tibble, one row per fake patient. `event`: 0 = censored,
#'   1 = death, 2 = recovery. `time` = days to event/censoring.
#' @export
simulate_cohort <- function(n = 2000,
                            analysis_date = as.Date("2026-12-02"),
                            snapshots = read_who_snapshots(),
                            target_cfr = 0.50,
                            missing_mechanism = c("none", "MCAR", "MAR", "MNAR"),
                            p_lost = 0.15,
                            mean_time_death = 9,
                            mean_time_recovery = 21,
                            mean_delay_death = 2,
                            mean_delay_recovery = 6,
                            outbreak_start = as.Date("2026-05-14"),
                            seed = NULL) {
  missing_mechanism <- match.arg(missing_mechanism)
  stopifnot(n > 0, target_cfr > 0, target_cfr < 1, p_lost >= 0, p_lost < 0.5)
  if (!is.null(seed)) set.seed(seed)

  # 1. notification dates
  # pick a random "case number" up to however many cases there were by analysis date,
  # then look up what date that case number was hit. so fake cases arrive like real ones did
  x <- c(as.numeric(outbreak_start), as.numeric(snapshots$data_as_of))
  y <- c(0, snapshots$confirmed_cases)
  a_num <- min(as.numeric(analysis_date), max(x))
  c_at_a <- stats::approx(x, y, xout = a_num)$y
  u <- stats::runif(n, 0, c_at_a)
  notif <- floor(stats::approx(y, x, xout = u, ties = "ordered")$y) # flipped x/y = case # -> date

  # 2. covariates. province split ~ WHO's numbers, rest are just reasonable guesses
  province <- sample(c("Ituri", "Nord-Kivu", "Other"), n, replace = TRUE,
                     prob = c(0.66, 0.28, 0.06))
  age_group <- sample(c("0-14", "15-44", "45+"), n, replace = TRUE,
                      prob = c(0.20, 0.55, 0.25))
  hcw <- stats::rbinom(n, 1, 0.02)

  # 3. who actually dies - logistic model
  # directions match WHO (NK highest CFR, health workers lowest), sizes made up
  lp <- 0.45 * (province == "Nord-Kivu") - 0.30 * (province == "Other") +
    0.25 * (age_group == "0-14") + 0.60 * (age_group == "45+") - 0.90 * hcw
  # find the intercept that makes the average death prob = target_cfr
  # this is how we know the true CFR is exactly 50%
  b0 <- stats::uniroot(function(b) mean(stats::plogis(b + lp)) - target_cfr,
                       c(-10, 10))$root
  died <- stats::rbinom(n, 1, stats::plogis(b0 + lp)) == 1

  # 4. timing
  # deaths happen fast (~9d), recoveries slow (~21d)
  # deaths get reported fast (~2d), recoveries slower (~6d, paperwork)
  # this gap is the whole reason resolved CFR comes out too high
  t_out <- ifelse(died,
                  stats::rgamma(n, shape = 4, scale = mean_time_death / 4),
                  stats::rgamma(n, shape = 9, scale = mean_time_recovery / 9))
  delay <- ifelse(died,
                  stats::rexp(n, 1 / mean_delay_death),
                  stats::rexp(n, 1 / mean_delay_recovery))

  # 5. loss to follow-up
  # weights picked so the average stays ~p_lost
  p_i <- switch(missing_mechanism,
                none = rep(0, n),
                MCAR = rep(p_lost, n),
                MAR  = p_lost * ifelse(province == "Nord-Kivu", 2, 0.6),
                MNAR = p_lost * ifelse(died, 0.4, 1.6))
  # dropout day is random and NOT tied to outcome. only counts if it's before the outcome gets reported
  t_lost <- stats::runif(n, 0, 30)
  lost <- stats::runif(n) < p_i & t_lost < t_out + delay

  # 6. what the analyst actually sees on analysis_date
  avail <- a_num - notif # days of follow-up so far
  observed <- !lost & (t_out + delay <= avail)
  # observed -> event time. lost -> dropout time. still waiting -> all follow-up so far
  time <- dplyr::case_when(
    observed ~ t_out,
    lost ~ pmin(t_lost, avail),
    TRUE ~ avail
  )
  event <- ifelse(observed, ifelse(died, 1L, 2L), 0L) # survival pkg coding

  tibble::tibble(
    id = seq_len(n),
    notif_date = as.Date(notif, origin = "1970-01-01"),
    province = factor(province, c("Ituri", "Nord-Kivu", "Other")),
    age_group = factor(age_group, c("0-14", "15-44", "45+")),
    hcw = hcw,
    true_death = died, # the truth. never have this irl
    lost = lost,
    time = pmax(time, 0.5), # survfit doesn't like 0
    event = event,
    obs_status = factor(c("Unresolved", "Death", "Recovery")[event + 1],
                        c("Death", "Recovery", "Unresolved"))
  )
}
