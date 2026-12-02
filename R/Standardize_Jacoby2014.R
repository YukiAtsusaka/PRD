library(dplyr)
library(here)
library(readr)
library(haven)

# 1. Load
df <- read_sav(here("raw", "Jacoby2014.sav"))

# 2. Items (7 political values, in item-code order 1..7 as defined by the raw
#    value labels of pt_value1..pt_value6: 1=FREEDOM, 2=EQUALITY,
#    3=ECONOMIC SECURITY, 4=MORALITY, 5=INDIVIDUALISM, 6=SOCIAL ORDER,
#    7=PATRIOTISM)
items <- c("ch_freedom", "ch_equality", "ch_economicsecurity",
           "ch_morality", "ch_individualism", "ch_socialorder", "ch_patriotism")

# 3. Choice columns (reconstruct per-item ranks from pt_value1..pt_value6.
#    pt_value_j = item code the respondent placed at rank j; the 7th item
#    is the one code in {1..7} not appearing in pt_value1..6.)
rank_slots <- paste0("pt_value", 1:6)
stopifnot(all(rank_slots %in% names(df)))

pt_vals <- as.matrix(df[, rank_slots])
mode(pt_vals) <- "integer"

# Keep only respondents with a valid full 1-7 permutation implied by the 6
# rank slots (all pt_value1..6 in {1..7}, all distinct).
valid_row <- apply(pt_vals, 1, function(r) {
  !any(is.na(r)) && all(r >= 1L & r <= 7L) && length(unique(r)) == 6L
})

df       <- df[valid_row, , drop = FALSE]
pt_vals  <- pt_vals[valid_row, , drop = FALSE]

# Vectorized per-item rank matrix: default rank 7 (the missing item), then
# overwrite each item's rank slot from pt_value1..6.
rank_mat <- matrix(7L, nrow = nrow(pt_vals), ncol = 7)
for (j in 1:6) {
  rank_mat[cbind(seq_len(nrow(pt_vals)), pt_vals[, j])] <- j
}
colnames(rank_mat) <- items
df <- bind_cols(df, as.data.frame(rank_mat))

# 4. Build standardized frame (observational — no experimental treatment)
dt <- df %>%
  mutate(unit  = row_number(),
         id    = row_number(),
         treat = 0L) %>%
  select(unit, id, treat, starts_with("ch_"),
         gender, race, educ, pid3, ideo5, inputstate)

names(dt) <- tolower(names(dt))
glimpse(dt)

# 5. Export
write_csv(dt, here("political-rankings", "jacoby-2014.csv"))

# 6. Finalize schema (drop ch_ prefix, add ranking summary column)
source(here::here("R", "finalize_schema.R"))
finalize_csv("jacoby-2014.csv")
