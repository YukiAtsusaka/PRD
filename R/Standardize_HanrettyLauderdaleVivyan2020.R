# NOTE: Hanretty, Lauderdale & Vivyan 2020 was dropped from the PRD on
# 2026-07-18 per Yuki (not part of the 27 canonical studies). This script is
# retained as historical record only; the resulting `hanretty-2020.csv` is
# NOT part of the DB. If you re-run it, delete the output afterward —
# validate_all.R will fail because there is no rank_specs / TYPES entry
# for it.

library(dplyr)
library(here)
library(readr)

# Hanretty, Chris, Benjamin E. Lauderdale, and Nick Vivyan. 2020.
# "A Choice-Based Measure of Issue Importance in the Electorate."
# American Journal of Political Science 64(3): 519-35.
#
# ── AGGREGATE RANKING (read this carefully) ───────────────────────────────────
# Unlike every other file in this database — where each row is one respondent's
# ranking — this file holds a single ELECTORATE-LEVEL ranking of 34 UK policy
# issues by importance. There is no per-respondent ranking in this study:
# respondents only (i) stated their own positions on 34 issues and (ii) made 3
# binary conjoint "manifesto A vs B" choices. The paper's Bayesian model infers
# a population importance statistic (chi) for each issue from how much positional
# disagreement on that issue reduces candidate support. Sorting the 34 issues by
# posterior-mean chi gives the ranking.
#
# Schema mapping for this aggregate file:
#   unit = 1 (the electorate as a single ranking unit)
#   id   = "electorate"
#   treat = 0 (no experimental contrast at this aggregate level)
#   ch_<issue> = that issue's importance RANK (1 = most important ... 34 = least)
#
# The paper also estimates importance for subgroups (age, gender, education,
# attention); those posteriors use a different parameterization (no chi
# parameter) and are left as a future extension.
#
# Posterior chi is extracted directly from the saved stanfit object via
# attr(p, "sim"), which avoids requiring the rstan package (not installed).
# This reproduces the manuscript's `apply(extract(posterior)$chi, c(2), mean)`.

# 1. Load posterior + issue labels
env <- new.env()
load(here("raw", "dropped_HanrettyLauderdaleVivyan2020_conjoint.Rdata"), envir = env)  # `posterior`
load(here("raw", "dropped_HanrettyLauderdaleVivyan2020_survey.Rdata"), envir = env)   # `issue_labels`

labels <- env$issue_labels
stopifnot(length(labels) == 34)

# 2. Items: 34 issues, in the posterior's chi[1..34] order (= issue_labels order)
items <- c(
  "ch_inflationunemployment", "ch_ceowages", "ch_highertaxrate",
  "ch_privacypolicing", "ch_offensivespeech", "ch_healthychoices",
  "ch_nhspublicprivate", "ch_foodsubsidy", "ch_zerohours", "ch_strikes",
  "ch_schoolcurriculum", "ch_unifunding", "ch_schooltracking", "ch_fracking",
  "ch_foxhunting", "ch_energysource", "ch_energyprice", "ch_netmigration",
  "ch_schoollanguage", "ch_railway", "ch_roadtolls", "ch_deathpenalty",
  "ch_cannabis", "ch_unemploymentsupport", "ch_socialcare", "ch_landdevelopment",
  "ch_socialhousing", "ch_bankinsurance", "ch_nuclearforces", "ch_armedforces",
  "ch_telephoneinternet", "ch_internationaltrade", "ch_eurelationship",
  "ch_foreignaid"
)
stopifnot(length(items) == 34)

# 3. Extract posterior-mean chi per issue (importance), pooling post-warmup
# draws across chains. Slots are read as attributes to bypass the rstan S4 class.
sim    <- attr(env$posterior, "sim")
warmup <- sim$warmup
chi_est <- vapply(seq_len(34), function(i) {
  nm <- paste0("chi[", i, "]")
  draws <- unlist(lapply(sim$samples, function(ch) {
    x <- ch[[nm]]
    x[(warmup + 1):length(x)]            # drop warmup
  }))
  mean(draws)
}, numeric(1))

# 4. Convert importance to ranks (1 = most important). No ties in continuous chi.
issue_rank <- rank(-chi_est, ties.method = "min")

# 5. Build the standardized (single-row) aggregate frame
dt <- as.data.frame(as.list(setNames(as.integer(issue_rank), items)))
dt <- dplyr::mutate(dt, unit = 1L, id = "electorate", treat = 0L) %>%
  dplyr::select(unit, id, treat, dplyr::all_of(items))

names(dt) <- tolower(names(dt))

glimpse(dt)

# 6. Export
write_csv(dt, here("political-rankings", "hanretty-2020.csv"))
