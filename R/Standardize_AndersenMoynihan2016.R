library(dplyr)
library(here)
library(readr)
library(haven)

# 1. Load
df <- read_dta(here("raw", "AndersenMoynihan2016.dta"))

# 2. Items
items <- c("ch_wellbeing", "ch_achievement", "ch_inclusiveness")

# 3. Build standardized frame  
dt <- df %>%
  mutate(unit = row_number(),
         id = schoolid,
         # Remap so treat=0 = No Discretion (control). The paper's own .do
         # file (Tables 3-4) uses no_discretion as the omitted reference
         # category, and PRD convention puts control at 0.
         # Raw labels: 1=High, 2=Low, 3=Medium, 4=No discretion.
         treat = dplyr::recode(as.integer(discretiontreatmentgroups),
                               `4` = 0L,   # No discretion (control, n=122)
                               `2` = 1L,   # Low       (n=38)
                               `3` = 2L,   # Medium    (n=35)
                               `1` = 3L),  # High      (n=35)
         ch_wellbeing = if_else(as.integer(wellbeingtoppriority) == 1L,
                                1L, NA_integer_),
         ch_achievement = NA_integer_,
         ch_inclusiveness = NA_integer_) %>%
  select(unit, id, treat, starts_with("ch_"),
         informationtreatment, discretiontreatment, group1)

names(dt) <- tolower(names(dt))

glimpse(dt)

# 4. Export
write_csv(dt, here("political-rankings", "andersen-moynihan-2016.csv"))

# Finalize schema: drop ch_ prefix and add ranking summary column
source(here::here("R", "finalize_schema.R"))
finalize_csv("andersen-moynihan-2016.csv")
