# NOTE: Pedersen 2025 was dropped from the PRD on 2026-07-18 per Yuki (not
# part of the 27 canonical studies). This script is retained as historical
# record only; the resulting `pedersen-2025.csv` is NOT part of the DB. If
# you re-run it, delete the output afterward — validate_all.R will fail
# because there is no rank_specs / TYPES entry for it.

library(dplyr)
library(tidyr)
library(here)
library(readr)
library(haven)

# Pedersen, Helene Helboe. 2025.
# "Legislator or Representative? Politicians' Tasks According to Voters."
# British Journal of Political Science 56: e4.
#
# YouGov 4-country panel (DK / UK / US / DE) eliciting voter preferences over
# 10 politician tasks. The paper uses three elicitation methods (time-
# allocation, rating, and conjoint). We standardize the *time-allocation*
# question (q3_1_1..q3_10_1), which is the cleanest direct ranking signal:
# respondents allocate percentages across the 10 tasks summing to 100.
#
# Five "functional" tasks (legislative work in parliament):
#   1 legislative scrutiny (familiarise with cases)
#   2 negotiations on political initiatives
#   3 attend parliamentary committee / chamber meetings
#   4 oversight of government administration
#   5 raise awareness in parliament
# Five "relational" tasks (constituency / public-facing work):
#   6 participate in local party association
#   7 maintain contact with constituency voters
#   8 engage in public debate
#   9 be accessible / show who they are as a person
#   10 clarify what they stand for as a politician
#
# Rank derivation: for each respondent, rank 1 = task with the highest time
# allocation, …, rank 10 = task with the lowest. Ties (e.g. two tasks both
# allocated 10%) are broken by ties.method = "min" so identical allocations
# share the higher rank position (faithful to the elicitation, where ties
# carry no information about which task is more important).
#
# Treatment = country (4 arms, 0-indexed). `monadic` column codes country
# (1 = DK, 2 = UK, 3 = US, 4 = DE per sample sizes matching the paper's
# Table 1). There is no within-country experimental manipulation on the
# time-allocation question.

# 1. Load
df <- read_dta(here("raw", "dropped_Pedersen2025.dta"))

# 2. Items (10 politician tasks)
items <- c("ch_legscrutiny", "ch_negotiations", "ch_parlmeetings",
           "ch_oversight", "ch_agendasetting",
           "ch_localparty", "ch_publicdebate", "ch_presentself",
           "ch_presentpolicy", "ch_contactconstituency")

alloc_cols <- paste0("q3_", 1:10, "_1")
stopifnot(all(alloc_cols %in% names(df)))

# 3. Treatment (country, 0-indexed)
# monadic: 1 = Denmark, 2 = UK, 3 = US, 4 = Germany
df <- df %>%
  mutate(treat = as.integer(monadic) - 1L)

# 4. Choice columns: convert time-allocation percentages to ranks (1 = top
# allocation). Drop respondents who skipped the time-allocation question
# (their q3_*_1 cells are all NA — same 1,427 respondents per column).
alloc <- df %>% select(all_of(alloc_cols))

# only keep rows where time allocations sum to 100 (the elicitation's
# completeness constraint)
keep <- rowSums(is.na(alloc)) == 0 & abs(rowSums(alloc) - 100) < 1e-6
df <- df[keep, ]
alloc <- alloc[keep, ]

# Convert each row to a 1-10 ranking. ties.method = "min" gives the higher
# (= more important) rank to tied allocations.
ranks <- t(apply(-as.matrix(alloc), 1, rank, ties.method = "min"))
colnames(ranks) <- items
df <- bind_cols(df, as.data.frame(ranks))

# 5. Build standardized frame
dt <- df %>%
  mutate(unit = row_number(),
         id   = row_number(),
         age  = as.integer(age),
         gender = as.integer(gender),
         polinterest = as.integer(q16),
         leftright   = as.integer(q17),
         trustmps    = as.integer(q9)) %>%
  select(unit, id, treat, starts_with("ch_"),
         age, gender, polinterest, leftright, trustmps)

names(dt) <- tolower(names(dt))

glimpse(dt)

# 6. Export
write_csv(dt, here("political-rankings", "pedersen-2025.csv"))
