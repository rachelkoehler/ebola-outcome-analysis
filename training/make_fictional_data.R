# makes the FICTIONAL line list for the intro workshop
# nothing here is real - made-up district, made-up disease, made-up people
# run from repo root: Rscript training/make_fictional_data.R
# (output is committed so learners don't need to run this)

set.seed(314)
n <- 400
start <- as.Date("2025-03-01")
data_cutoff <- as.Date("2025-05-15") # "today" in the exercise

# epidemic curve goes up then levels off
onset <- start + round(rgamma(n, shape = 4, rate = 4 / 45))
onset <- sort(pmin(onset, data_cutoff - 1))

age <- round(pmin(pmax(rnorm(n, 34, 17), 1), 85))
health_worker <- rbinom(n, 1, 0.06) == 1
site <- sample(c("Treatment centre A", "Treatment centre B", "Community"), n,
               replace = TRUE, prob = c(0.45, 0.35, 0.20))

# true outcome - older + community = worse. true overall roughly 40%
lp <- -0.9 + 0.025 * (age - 34) + ifelse(site == "Community", 1.4, 0) - ifelse(health_worker, 0.6, 0)
died <- rbinom(n, 1, plogis(lp)) == 1

# deaths come fast, recoveries slow
days_to_outcome <- ifelse(died, round(rgamma(n, 3, 3 / 8)), round(rgamma(n, 6, 6 / 20)))
outcome_date <- onset + days_to_outcome

# what the surveillance team actually knows on the cutoff date
recorded <- ifelse(outcome_date > data_cutoff, "in care", ifelse(died, "died", "recovered"))
# some get lost - community cases + survivors lost more (nobody tells you they got better)
lost <- runif(n) < ifelse(site == "Community", 0.20, 0.05) + ifelse(!died, 0.08, 0)
recorded[lost & recorded != "in care"] <- "unknown"
# blanks: age missing for some, like real forms
age_rec <- age
age_rec[runif(n) < 0.07] <- NA

# last time anyone checked on them: outcome date if known, cutoff if still in care,
# somewhere in between if lost
last_contact <- outcome_date
last_contact[recorded == "in care"] <- data_cutoff
lost_i <- recorded == "unknown"
last_contact[lost_i] <- onset[lost_i] + floor(runif(sum(lost_i)) * pmax(days_to_outcome[lost_i], 1))

d <- data.frame(
  patient_id = sprintf("RB-%03d", seq_len(n)),
  onset_date = onset,
  site = site,
  age = age_rec,
  health_worker = health_worker,
  outcome = recorded,
  outcome_date = ifelse(recorded %in% c("died", "recovered"), format(outcome_date), NA),
  last_contact_date = last_contact,
  true_outcome_FOR_INSTRUCTOR = ifelse(died, "died", "recovered")
)
dir.create("training/data", showWarnings = FALSE)
write.csv(d[names(d) != "true_outcome_FOR_INSTRUCTOR"], "training/data/riverbend_line_list.csv", row.names = FALSE)
# answer key (instructors only - the "truth" learners never get in real life)
write.csv(d[c("patient_id", "true_outcome_FOR_INSTRUCTOR")], "training/data/riverbend_truth_INSTRUCTOR.csv", row.names = FALSE)
