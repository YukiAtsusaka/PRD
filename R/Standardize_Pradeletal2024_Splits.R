library(dplyr)
library(stringr)
library(here)
library(readr)

# 1. Load raw
load(here("raw", "Pradeletal2024.RData"))
df <- iit2

# 2. Items + rank columns
items <- c("ch_Civil", "ch_Uncivil", "ch_Intolerant", "ch_Threatening")
rank_columns <- grep("^rank_", names(df), value = TRUE)
stopifnot(length(rank_columns) == length(items))
df <- df %>% rename_with(~ items, all_of(rank_columns))

# 3. Recode treatment string to numeric 
df <- df %>%
  mutate(D_clean = str_squish(str_to_lower(treatment))) %>%
  filter(D_clean != "threatening (new)") %>%
  mutate(
    D_num = case_when(
      D_clean == "control"                       ~ 0L,
      D_clean == "non-group-related control"     ~ 1L,
      D_clean == "uncivil"                       ~ 2L,
      D_clean == "intolerant"                    ~ 3L,
      D_clean == "threatening"                   ~ 4L,
      TRUE                                       ~ NA_integer_
    )
  )

source(here::here("R", "finalize_schema.R"))

# 4. Helper: filter to a pair, relabel treat to 0/1, build standardized frame,
#    then finalize (drop ch_ prefix, add ranking column)
build_split <- function(df, base_arm, treat_arm, out_name) {
  d <- df %>%
    filter(D_num %in% c(base_arm, treat_arm)) %>%
    mutate(treat = if_else(D_num == base_arm, 0L, 1L)) %>%
    mutate(unit = row_number(),
           id   = row_number()) %>%
    select(unit, id, treat, starts_with("ch_"), everything()) %>%
    select(-c(handle, remove, D_clean, D_num))
  names(d) <- tolower(names(d))
  
  write_csv(d, here("political-rankings", out_name))
  finalize_csv(out_name)
  
  cat(sprintf(
    "  %s: %d rows (base arm %d -> treat=0, treat arm %d -> treat=1)\n",
    out_name, nrow(d), base_arm, treat_arm
  ))
  invisible(d)
}

# 5. Build the 4 splits
cat("Building 4 pairwise splits of Pradel LGBTQ-replication:\n")
build_split(df, base_arm = 0L, treat_arm = 2L, out_name = "pradel-etal-2024-uncivil.csv")
build_split(df, base_arm = 0L, treat_arm = 3L, out_name = "pradel-etal-2024-intolerant.csv")
build_split(df, base_arm = 0L, treat_arm = 4L, out_name = "pradel-etal-2024-threatening.csv")
build_split(df, base_arm = 1L, treat_arm = 0L, out_name = "pradel-etal-2024-groupeffect.csv")
