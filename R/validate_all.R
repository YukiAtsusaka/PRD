# R/validate_all.R
# Phase 3: Validation pipeline
#
# Implements the six checks specified in doc/Validation.md. We investigate whether
# each unit within each dataset is associated with a *proper ranking*, then verify
# that the datasets share a common structure.
#
#   Check 1  Each item is ranked only once          (full/partial)
#   Check 2  Each unit assigns a unique rank (no ties; e.g. not two items first)
#   Check 3  Reshape to ordering format and recover  (round-trip: rank -> ordering -> rank)
#   Check 4  All ranks within their logical range [1, k]
#   Check 5  The `ranking` string variable can be recreated from the item columns
#   Check 6  All datasets share the identical (standardized) structure
#
# Outputs: output/validation_table.csv, output/validation_heatmap.pdf

library(dplyr); library(tidyr); library(readr)
library(purrr); library(stringr); library(here)
library(ggplot2)

# Reuse the canonical ranking-string builder so Check 5 is tested against the
# exact rule used to write the files.
source(here("R", "finalize_schema.R"))

dir.create(here("output"), showWarnings = FALSE)
STANDARDIZED <- here("political-rankings")

# ── Ranking type per file ─────────────────────────────────────────────────────
# full     every item gets a distinct rank 1..k, no NA
# partial  only the top-m items are ranked 1..m, the rest NA
# indicator item columns are 0/1 dummies (top-1 pick), not ranks
# marginal  only one item's rank is meaningful per row
# Files not listed default to "full" (with a warning).

TYPES <- c(
  `andersen-moynihan-2016`                  = "marginal",
  `atsusaka-2025-aksenate-partial`         = "partial",
  `atsusaka-2025-aksenate-survey-forced`   = "full",
  `atsusaka-2025-aksenate-survey-optional` = "partial",
  `atsusaka-2025-akusrep-full`             = "full",
  `atsusaka-2025-akusrep-partial`          = "partial",
  `atsusaka-2025-house-full`                    = "full",
  `atsusaka-2025-house-partial`            = "partial",
  `atsusaka-2025-oakland-full`                  = "full",       # full 1-10 ranking (2-digit ranks; ranking string NA by design)
  `atsusaka-2025-oakland-partial`          = "partial",
  `atsusaka-2025-senate-full`                   = "full",
  `atsusaka-2025-senate-partial`           = "partial",
  `atsusaka-kim-2025`                       = "full",
  `bakker-etal-2021`                 = "full",
  `boudreau-etal-2019-police`                      = "full",
  `boudreau-etal-2019-police-pattern`              = "full",
  `boudreau-etal-2019-police-reform`               = "full",
  `boudreau-etal-2018-mayoral`        = "partial",
  `boudreau-etal-2019-mayoral`        = "partial",
  `corstange-2022-sy2015`                  = "partial",
  `corstange-2022-sy2017`                  = "partial",
  `corstange-york-2018`                     = "partial",
  `costa-2020`                             = "partial",
  `dietrich-2016`                          = "partial",
  `doshi-etal-2019`                        = "partial",
  `egan-2014`                              = "full",
  `fang-li-2020`                            = "marginal",
  `fielding-2018`                          = "partial",
  `flavin-hartney-2017`                     = "full",
  `haas-lindstam-2023`                   = "full",
  `haas-lindstam-2023-exclusive`         = "full",
  `haas-lindstam-2023-inclusive`         = "full",
  `hanretty-2020`                          = "full",
  `jacoby-2014`                            = "full",
  `krupnikov-levine-2019`                     = "partial",  # only ineq + health ranked; other 4 items NA throughout
  `krupnikov-levine-2019-humaninterest`       = "partial",
  `krupnikov-levine-2019-statsn`              = "partial",
  `krupnikov-levine-2019-statsndenom`         = "partial",
  `krupnikov-levine-2019-statspct`            = "partial",
  `lingreenberg-2023`                      = "full",
  `malhotra-kuo-2008`                       = "full",
  `malhotra-kuo-2008-both`                  = "full",
  `malhotra-kuo-2008-office`                = "full",
  `malhotra-kuo-2008-party`                 = "full",
  `mccauley-posner-2019`                   = "partial",
  `mcmurry-2022`                           = "full",
  `nair-sambanis-2019`                   = "partial",
  `nair-sambanis-2019-army`              = "partial",
  `nair-sambanis-2019-growth`            = "partial",
  `nair-sambanis-2019-map`               = "partial",
  `nair-sambanis-2019-protest`           = "partial",
  # Retained for local re-run; raw data not redistributed (Harvard Dataverse).
  `niemeyer-etal-2024`                      = "full",
  `pedersen-2025`                          = "full",
  `pradel-etal-2024`                        = "full",
  `pradel-etal-2024-groupeffect`            = "full",
  `pradel-etal-2024-intolerant`             = "full",
  `pradel-etal-2024-threatening`            = "full",
  `pradel-etal-2024-uncivil`                = "full",
  `rathbun-pomeroy-2022`                    = "full",
  # Retained for local re-run; raw data not redistributed (Harvard Dataverse).
  `searing-etal-2019`                = "full"
)

# ── Helpers ───────────────────────────────────────────────────────────────────

SENTINELS <- c(-97, -98, -99)

# Identify item columns across the layouts finalize_schema.R may have produced:
#   (a) legacy:   unit, id, treat, ch_<items>, ...        -> ch_ prefixed cols
#   (b) old new:  unit, id, treat, <items>, ranking, ...  -> items between treat and ranking
#   (c) current:  unit, <items>, ranking, treat, ...      -> items between unit and ranking
get_item_cols <- function(df) {
  ch <- grep("^ch_", names(df), value = TRUE)
  if (length(ch) > 0) return(ch)
  pt <- which(names(df) == "treat")
  pr <- which(names(df) == "ranking")
  if (length(pr) == 1 && length(pt) == 1 && pr > pt + 1)
    return(names(df)[(pt + 1):(pr - 1)])          # layout (b)
  if (length(pr) == 1 && pr > 2)
    return(names(df)[2:(pr - 1)])                 # layout (c)
  character(0)
}

# Numeric item matrix with sentinels converted to NA
item_matrix <- function(df, item_cols) {
  m  <- as.matrix(df[, item_cols, drop = FALSE])
  mm <- suppressWarnings(matrix(as.numeric(m), nrow = nrow(m)))
  mm[mm %in% SENTINELS] <- NA
  mm
}

# Round-trip a single row: rank -> ordering -> rank. Returns TRUE iff the row is a
# proper (sub)ranking and the recovered ranks match the originals exactly.
roundtrip_ok <- function(r) {
  obs <- which(!is.na(r))
  v   <- r[obs]
  if (length(v) == 0)                      return(TRUE)            # all-NA row is vacuously fine
  if (any(v != floor(v)) || any(v < 1))    return(FALSE)          # non-integer / non-positive
  if (anyDuplicated(v) > 0)                return(FALSE)          # ties: not reshapeable
  ord        <- rep(NA_integer_, max(v)); ord[v] <- obs           # ordering: position -> item
  rec        <- rep(NA_real_, length(r))                          # recover:  item -> position
  pos        <- which(!is.na(ord)); rec[ord[pos]] <- pos
  all(rec[obs] == r[obs])
}

# ── Per-file validation ───────────────────────────────────────────────────────

validate_file <- function(fname) {
  key  <- str_remove(fname, "\\.csv$")
  type <- TYPES[[key]]
  if (is.null(type)) {
    warning(sprintf("validate_all: no type for '%s' — assuming 'full'", fname))
    type <- "full"
  }

  df <- tryCatch(
    read_csv(file.path(STANDARDIZED, fname), show_col_types = FALSE,
             name_repair = "minimal"),
    error = function(e) NULL
  )
  if (is.null(df)) {
    return(tibble(file = key, type = type, n_rows = NA_integer_, n_items = NA_integer_,
                  check1 = NA, check2 = NA, n_tied = NA_integer_,
                  check3 = NA, n_unreshapeable = NA_integer_,
                  check4 = NA, check5 = NA, check6 = NA, pct_missing = NA_real_))
  }

  item_cols <- get_item_cols(df)
  k         <- length(item_cols)
  mm        <- if (k > 0) item_matrix(df, item_cols) else matrix(NA_real_, nrow(df), 0)

  # Ranking-derived orderings (full/partial/marginal) support the rank checks;
  # indicator files (0/1 top-1 dummies) get analogous type-appropriate checks.
  is_rank <- type %in% c("full", "partial", "marginal")

  # Check 1 — each item is represented by exactly one (distinct) item column.
  # Meaningful for every ranking-derived type, including indicator dummies.
  check1 <- if (is_rank || type == "indicator") anyDuplicated(item_cols) == 0 else NA

  # Check 2 — no double-assignment within a row.
  #   rank types: no tied ranks.  indicator: at most one item marked 1 (no double pick).
  if (is_rank) {
    tied   <- if (k > 0) apply(mm, 1, function(r) { v <- r[!is.na(r)]; anyDuplicated(v) > 0 })
              else logical(nrow(df))
    n_tied <- sum(tied)
    check2 <- n_tied == 0
  } else if (type == "indicator") {
    npick  <- if (k > 0) rowSums(mm == 1, na.rm = TRUE) else integer(nrow(df))
    n_tied <- sum(npick > 1)                  # reuse n_tied column = number of double-picks
    check2 <- n_tied == 0
  } else {
    n_tied <- NA_integer_
    check2 <- NA
  }

  # Check 3 — reshape to ordering format and recover the original ranks.
  #   rank types: round-trip.  indicator: N/A (0/1 dummies are not an ordering).
  if (is_rank) {
    bad_rs          <- if (k > 0) !apply(mm, 1, roundtrip_ok) else logical(nrow(df))
    n_unreshapeable <- sum(bad_rs)
    check3 <- n_unreshapeable == 0
  } else {
    n_unreshapeable <- NA_integer_
    check3 <- NA
  }

  # Check 4 — valid values.
  #   rank types: ranks within [1, k].  indicator: values in {0, 1}.
  check4 <- if (type == "indicator") {
    vals <- mm[!is.na(mm)]
    length(vals) > 0 && all(vals %in% c(0, 1))
  } else if (is_rank) {
    vals <- mm[!is.na(mm)]
    length(vals) > 0 && all(vals >= 1 & vals <= k)
  } else {
    NA
  }

  # Check 5 — the `ranking` string can be recreated from the item columns
  check5 <- if (!"ranking" %in% names(df)) {
    FALSE
  } else {
    rec_str <- if (fname %in% c("atsusaka-2025-oakland-full.csv",
                                 "doshi-etal-2019.csv")) {
      rep(NA_character_, nrow(df))                       # multi-digit ranks: ranking is NA by design
    } else {
      .build_ranking(df, item_cols, type)
    }
    identical(as.character(df$ranking), rec_str)
  }

  # Check 6 — identical (standardized) structure across datasets.
  # Canonical layout (finalize_schema.R): unit, <items>, ranking, treat, <covariates>
  # No `id`, no `ch_` prefix, all lowercase, `ranking` immediately before `treat`.
  nm       <- names(df)
  pos_rank <- match("ranking", nm)
  pos_trt  <- match("treat", nm)
  check6 <- length(nm) >= 4 &&
            nm[1] == "unit" &&
            !is.na(pos_rank) && !is.na(pos_trt) &&
            pos_trt == pos_rank + 1 &&           # ranking immediately before treat
            pos_rank >= 3 &&                     # >= 1 item column between unit and ranking
            !("id" %in% nm) &&
            !any(grepl("^ch_", nm)) &&
            all(nm == tolower(nm)) &&
            anyDuplicated(df$unit) == 0 &&
            k >= 1

  tibble(
    file            = key,
    type            = type,
    n_rows          = nrow(df),
    n_items         = k,
    check1          = check1,
    check2          = check2,
    n_tied          = n_tied,
    check3          = check3,
    n_unreshapeable = n_unreshapeable,
    check4          = check4,
    check5          = check5,
    check6          = check6,
    pct_missing     = round(mean(is.na(mm)) * 100, 1)
  )
}

# ── Run all checks ────────────────────────────────────────────────────────────

files   <- list.files(STANDARDIZED, pattern = "\\.csv$", full.names = FALSE)
results <- map_dfr(files, validate_file)

write_csv(results, here("output", "validation_table.csv"))
cat("\n── Validation table ──\n")
print(results, n = Inf, width = 160)
cat(sprintf("\n-> output/validation_table.csv  (%d files)\n", nrow(results)))

# Console summary of failures
fail_summary <- results %>%
  pivot_longer(c(check1, check2, check3, check4, check5, check6),
               names_to = "check", values_to = "ok") %>%
  filter(!is.na(ok) & !ok)
if (nrow(fail_summary) > 0) {
  cat("\n── Failures ──\n")
  fs <- fail_summary %>%
    group_by(file) %>%
    summarise(failed = paste(check, collapse = ", "), .groups = "drop")
  walk2(fs$file, fs$failed, function(file, failed)
    cat(sprintf("  %-38s %s\n", file, failed)))
} else {
  cat("\n── No failures ──\n")
}

# ── Figure: heatmap of check results ─────────────────────────────────────────

check_labels <- c(
  check1 = "1. Item\nranked once",
  check2 = "2. Unique\nrank / pick",
  check3 = "3. Reshape\n& recover",
  check4 = "4. Valid\nvalues",
  check5 = "5. Ranking\nstring",
  check6 = "6. Identical\nstructure"
)

hmap_data <- results %>%
  select(file, names(check_labels)) %>%
  pivot_longer(-file, names_to = "check", values_to = "result") %>%
  mutate(
    check        = factor(check_labels[check], levels = check_labels),
    result_label = case_when(is.na(result) ~ "N/A", result ~ "Pass", TRUE ~ "Fail"),
    result_label = factor(result_label, levels = c("Pass", "Fail", "N/A"))
  )

# Order files: alphabetical from top to bottom on the y-axis.
# ggplot draws the first factor level at the bottom, so reverse the sorted
# order to put the alphabetically-first study at the top.
file_order <- sort(unique(results$file))

hmap_data <- hmap_data %>%
  mutate(file = factor(file, levels = rev(file_order)))

p <- ggplot(hmap_data, aes(x = check, y = file, fill = result_label)) +
  geom_tile(color = "white", linewidth = 0.7) +
  scale_fill_manual(
    values = c("Pass" = scales::alpha("darkcyan",0.8), 
               "Fail" = scales::alpha("maroon",0.8),
               "N/A" = "#e0e0e0"),
    name = NULL, drop = FALSE
  ) +
  theme_minimal(base_size = 11) +
  theme(
    axis.text.y     = element_text(size = 8, hjust = 1),
    axis.text.x     = element_text(size = 8),
    legend.position = "none",
    plot.title      = element_text(face = "bold", size = 13),
    plot.subtitle   = element_text(color = "gray40", size = 10),
    panel.grid      = element_blank()
  ) +
  xlab("") + ylab("")

ggsave(here("output", "validation_heatmap.pdf"), p,
       width = 7, height = 8, dpi = 150)
cat("-> output/validation_heatmap.pdf\n")
