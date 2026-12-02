library(dplyr)
library(tidyr)
library(here)
library(readr)
library(readxl)

# 1. Load
df <- readxl::read_excel(here::here("raw", "Fielding2018.xlsx"))

# 2. Items (the 7 parties on the paper's imaginary-AV ballot: Conservative,
#    Labour, Liberal Democrat, Green, Respect, UKIP, BNP. Only UKIP and BNP
#    positions are released in the replication data; the other 5 parties are
#    NA for every row — same "partial with most items unobserved" pattern used
#    for nair-sambanis-2019 where only Indian rank is observed.)
items <- c("ch_conservative", "ch_labour", "ch_liberal_democrat",
           "ch_green", "ch_respect", "ch_ukip", "ch_bnp")

# 3. Recode rankings
# rank = 7 - value for 1-6; value 0 (7th/unranked) -> NA.
to_rank <- function(x) ifelse(is.na(x) | x == 0, NA_integer_, 7L - as.integer(x))

df <- df %>%
  transmute(
    aaid, seat, region, `England-not-London`, archatown,
    `if-kids`, `if-beneficiary`, `if-graduate`, `if-low-quals`, `if-widowed`,
    `if-separated`, `if-divorced`, `if-single`, `if-female`, `if-religious`, age,
    ch_conservative     = NA_integer_,
    ch_labour           = NA_integer_,
    ch_liberal_democrat = NA_integer_,
    ch_green            = NA_integer_,
    ch_respect          = NA_integer_,
    ch_ukip             = to_rank(UKIP_rank),
    ch_bnp              = to_rank(BNP_rank)
  ) %>%
  # Drop rows with no observed rank (both UKIP & BNP unranked/missing) and the
  # 4 improper rows where the two observed items share the same nonzero rank.
  filter(!(is.na(ch_ukip) & is.na(ch_bnp))) %>%
  filter(is.na(ch_ukip) | is.na(ch_bnp) | ch_ukip != ch_bnp)

# 4. Build standardized frame (observational — no experimental arm; archatown
#    is a historical-geographic covariate per Fielding's design, NOT a treat.)
dt <- df %>%
  mutate(unit = row_number(),
         id = aaid,
         treat = 0L) %>%
  select(unit, id, treat, starts_with("ch_"), everything()) %>%
  select(-aaid)

names(dt) <- tolower(names(dt))

glimpse(dt)

# 5. Export
write_csv(dt, here("political-rankings", "fielding-2018.csv"))

# Finalize schema: drop ch_ prefix and add ranking summary column
source(here::here("R", "finalize_schema.R"))
finalize_csv("fielding-2018.csv")
