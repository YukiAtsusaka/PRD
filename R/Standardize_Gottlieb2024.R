# NOTE: Gottlieb 2024 was dropped from the PRD on 2026-07-18 per Yuki (not
# part of the 27 canonical studies). This script is retained as historical
# record only; the resulting `gottlieb-2024.csv` is NOT part of the DB. If
# you re-run it, delete the output afterward — validate_all.R will fail
# because there is no rank_specs / TYPES entry for it.

library(dplyr)
library(here)
library(readr)
library(haven)

# 1. Load
df <- read_dta(here("raw", "dropped_Gottlieb2024.dta"))

# 2. Items
# Top-1 national priority from 11 options (value-labeled 0-10)
# Convert to dummy indicators for each option
# Main items per paper: education, health, pensions, clean streets, security,
#   electricity, water, roads, personal help, food production, other

# 3. Build standardized frame (treatment, ch_* dummies, covariates inline)
dt <- df %>%
  mutate(unit = row_number(),
         id = row_number(),
         treat = as.integer(T1_final),  # binary fiscal policy treatment (0=control, 1=treatment)
         priority = as.integer(prioritynat),
         ch_education       = as.integer(priority == 0L),
         ch_healthcare       = as.integer(priority == 1L),
         ch_pensions         = as.integer(priority == 2L),
         ch_cleanstreets     = as.integer(priority == 3L),
         ch_security         = as.integer(priority == 4L),
         ch_electricity      = as.integer(priority == 5L),
         ch_water            = as.integer(priority == 6L),
         ch_roads            = as.integer(priority == 7L),
         ch_personalhelp     = as.integer(priority == 8L),
         ch_foodproduction   = as.integer(priority == 9L),
         ch_other            = as.integer(priority == 10L)) %>%
  select(unit, id, treat, starts_with("ch_"),
         type, commune, gender, age, edu, taxquestions,
         assoc, enumerator, T1_final)

names(dt) <- tolower(names(dt))

glimpse(dt)

# 4. Export
write_csv(dt, here("political-rankings", "gottlieb-2024.csv"))

# Finalize schema: drop ch_ prefix and add ranking summary column
source(here::here("R", "finalize_schema.R"))
finalize_csv("gottlieb-2024.csv")
