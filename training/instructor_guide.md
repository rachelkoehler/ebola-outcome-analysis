# Instructor guide: Understanding Case Fatality Ratios in Incomplete Health Data

This guide goes with `introductory_workshop.qmd`. The workshop uses a **fictional** line list
(`data/riverbend_line_list.csv`) made by `make_fictional_data.R`. Don't give learners the
answer key (`data/riverbend_truth_INSTRUCTOR.csv`) until the wrap-up.

## At a glance

| | |
|---|---|
| Audience | Surveillance officers, data managers, MPH students |
| Prerequisites | Read a CSV in R; basic `dplyr` |
| Group size | 6–25; pairs work best |
| Duration | ~2 h (1 h 45 min content + breaks) |
| Materials | R + RStudio with `dplyr`, `ggplot2`, `survival`; projector; whiteboard |
| Follow-on | `drc_case_study_en.qmd` / `drc_case_study_fr.qmd` (real DRC 2026 data) |

## Key numbers (as of the 15 May cutoff)

| Quantity | Value |
|---|---|
| Patients | 400 |
| Died / recovered / in care / unknown | 96 / 154 / 115 / 35 |
| Crude CFR | 24% |
| Resolved CFR | 38% |
| Aalen–Johansen (60 days) | 31% |
| Bounds | 24%–62% |
| **True CFR (hidden)** | **31%** |
| Age missing | 28 records |

## Session plan

| Time | Section | What to do | Key point |
|---|---|---|---|
| 0:00 | Intro (5 min) | Show the "Fictional data" box. Ask: "What's the CFR?" and write the guesses on the board | There's no single answer |
| 0:05 | Part 1: Denominators (20 min) | Live-code the worked example; pairs do Ex 1.1 | Same deaths, different denominators |
| 0:25 | Part 2: Incomplete outcomes (25 min) | Show the weekly bar chart; Ex 2.1 | Crude is low and resolved is high, for *timing* reasons |
| 0:50 | Break (10 min) | | |
| 1:00 | Part 3: Missing vs censored (25 min) | Go through the table slowly; live-code the survival estimate; Ex 3.1 | Censoring resolves with time; missing data doesn't |
| 1:25 | Part 4: Communicating uncertainty (20 min) | Ex 4.1 in pairs; 2–3 pairs read their bulletin aloud | Report a range plus what would narrow it |
| 1:45 | Part 5: Aggregate data (10 min) | Whole-group discussion, Ex 5.1 | Line lists allow better methods |
| 1:55 | Wrap-up (5 min) | Reveal the true CFR and compare with the board | |

## Common misconceptions

- **"The resolved CFR is more accurate because it only uses known outcomes."** It is biased
  upward whenever deaths are recorded faster than recoveries. Use the median-time table in
  Part 2 to show this.
- **"A blank cell means zero."** A blank means not reported. Point to the missing `age` values.
- **"Censored means missing."** A censored patient has *partial* information: they were alive
  until a known date. Survival methods use that information.
- **"A narrow confidence interval means we know the CFR."** The CI covers sampling error only.
  In Part 4, the bounds are about 10× wider than the CI.
- **"Survival methods fix everything."** They still need follow-up times (a line list) and
  assume censoring is non-informative. In this dataset, survivors are lost more often, so even
  the Aalen–Johansen estimate can be slightly off.

## Discussion prompts

- "In your setting, which outcome gets recorded more reliably: deaths or discharges? Why?"
- "Who decides which CFR goes in the press release? What should they be told?"
- "If community deaths are common, what does that say about access to care, not just about
  the virus?"
- "What would make outcome follow-up easier for field teams?" (transport, phones, payment of
  staff, insecurity)

## Answer key

**Ex 1.1:** the community site has the highest CFR under both definitions. Gaps are largest
where there are many unresolved patients. Accept any reasoning that links the gap to the share
of patients without an outcome.

**Ex 2.1:** at 15 April the two estimates are further apart than at 15 May, because a larger
share of patients are unresolved earlier.

**Ex 3.1:** 28 records are missing age. This is missing data, not censoring. Good answers
report the count, compare patients with missing age to the rest, and then use complete-case
analysis with a caveat, or multiple imputation.

**Ex 4.1:** a good bulletin (1) defines the CFR, (2) gives the 24–62% range, (3) says how many
patients are unresolved, and (4) names the action that would narrow the range (tracing lost
patients and recording discharges).

**Ex 5.1:** best answers are "confirmed patients currently in care" and "deaths split into
community and treatment-centre deaths". Also accept "number lost to follow-up" or "median time
to recovery".

## Adapting the workshop

- **Short version (60 min):** Parts 1, 2 and 4 only; skip the survival code.
- **No R:** open the CSV in Excel and do Parts 1, 2, 4 and 5 with pivot tables. Part 3 then
  becomes a discussion.
- **French-speaking groups:** the DRC case study has a French version. A French translation of
  this introductory workshop has not been made yet.
- **New data:** change `set.seed()` or the parameters in `make_fictional_data.R`. The answer
  key numbers above will then change.
