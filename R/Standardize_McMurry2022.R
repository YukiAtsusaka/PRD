library(dplyr)
library(here)
library(readr)
library(readxl)

# 1. Load
df <- readxl::read_excel(here::here("raw", "McMurry2022.xlsx"))

# 2. Items
items <- c("ch_Tribe", "ch_Nationality", "ch_Religion", "ch_Gender")

# 3. Choice columns
rank_columns <- grep("_rank$", names(df), value = TRUE)
df <- df %>% rename_with(~ items, all_of(rank_columns))

# 4. Filter out 5 typo rows where the respondent gave duplicate rank values
#    across the 4 items.
keep <- apply(df[, items], 1, function(r) !anyNA(r) && length(unique(r)) == length(r))
df <- df[keep, ]

# 5. Treatment (3-arm from ipra_factor, per paper design: Table 3 uses Control
#    vs Identity only, Table A.37 uses all three. Raw's pre-collapsed `treat`
#    is dropped because it merges Identity + Material and cannot support
#    Table 3.)
df <- df %>%
  mutate(treat = dplyr::case_when(
    ipra_factor == "Control"  ~ 0L,
    ipra_factor == "Identity" ~ 1L,
    ipra_factor == "Material" ~ 2L,
    TRUE                      ~ NA_integer_
  ))

# 6. Build standardized frame
dt <- df %>%
  mutate(unit = row_number()) %>%
  select(unit, id, treat, starts_with("ch_"), everything()) %>%
  select(-c(ipra_factor, edu_hs))
# Drop the raw's pre-collapsed `treat` — replaced above by our 3-arm treat.
dt <- dt[, !duplicated(names(dt))]

names(dt) <- tolower(names(dt))



glimpse(dt)

# 5. Export
write_csv(dt, here("political-rankings", "mcmurry-2022.csv"))

# Finalize schema: drop ch_ prefix and add ranking summary column
source(here::here("R", "finalize_schema.R"))
finalize_csv("mcmurry-2022.csv")
