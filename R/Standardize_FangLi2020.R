library(dplyr)
library(here)
library(readr)
library(haven)

# 1. Load
df <- read_dta(here("raw", "FangLi2020.dta"))

# 2. Build choice set and standardized frame
dt <- df %>%
  mutate(unit = row_number(),
         id = row_number(),
         treat = as.integer(interaction(historical, powerful, valuable, island,
                                        drop = TRUE)) - 1L,
         # Flip rank direction to PRD convention (1 = MOST important, 7 = LEAST).
         # Raw `rank_defense` uses 1 = LEAST important, 7 = MOST — verified via
         # cross-tab against raw binary `defense` (top-issue indicator): all 735
         # respondents with defense=1 have rank_defense=7.
         ch_defense = 8L - as.integer(rank_defense),
         ch_economicdevelopment = NA_integer_,
         ch_socialstability = NA_integer_,
         ch_democracy = NA_integer_,
         ch_corruption = NA_integer_,
         ch_incomeinequality = NA_integer_,
         ch_environment = NA_integer_) %>%
  select(unit, id, treat, starts_with("ch_"),
         defense_topissue = defense,      # raw `defense` is a binary "National Defense
                                          # Top Issue" covariate; rename to avoid
                                          # collision with the `defense` item column
                                          # after finalize strips the ch_ prefix.
         historical, powerful, valuable, island,
         age, income, han, male, eastern, central, rural,
         college, SOE, ccp, socialstatus, news)

names(dt) <- tolower(names(dt))

glimpse(dt)

# 3. Export
write_csv(dt, here("political-rankings", "fang-li-2020.csv"))

# Finalize schema: drop ch_ prefix and add ranking summary column
source(here::here("R", "finalize_schema.R"))
finalize_csv("fang-li-2020.csv")
