# R/replicate_findings.R
# Phase 3: Replication of published, ranking-based findings.
#
# Reproduces the headline ranking statistic of four source papers directly from
# the standardized files, confirming that standardization preserved substantive
# content. Specified in doc/Validation.md ("Replication of published findings").
# Every estimate is reported with a 95% confidence interval.
#
#   atsusaka-kim-2025    bias-corrected average rank of each identity    (rankingQ::imprr_direct)
#   krupnikov-levine-2019  % ranking health care first, by arm            (Wald binomial CI)
#   haas-lindstam-2023   Fig. 5: demand for Hindu vs Muslim leadership  (shares + pro-Hindu bias by arm)
#   corstange-york-2018  proportions of the three respondent clusters   (Wald binomial CI)
#
# Outputs: output/replication_results.csv, output/replication_findings.{pdf,png}

library(dplyr); library(tidyr); library(readr)
library(stringr); library(here); library(ggplot2)
library(patchwork); library(rankingQ)

dir.create(here("output"), showWarnings = FALSE)
STD <- here("political-rankings")
rd  <- function(f) read_csv(file.path(STD, f), show_col_types = FALSE, name_repair = "minimal")
Z   <- qnorm(0.975)   # 1.959964 — 95% CI multiplier

# CVD-safe palette (Okabe-Ito blue for single-series; sequential blues for ordinal rank)
BLUE   <- "darkcyan"
SEQ3   <- c(`1st` = "maroon", `2nd` = "darkcyan", `3rd` = "#08306b")
INK    <- "#222222"
EBAR   <- "gray25"    # error-bar ink

base_theme <- theme_minimal(base_size = 11) +
  theme(
    plot.title      = element_text(face = "bold", size = 11.5, color = INK),
    plot.subtitle   = element_text(size = 8.8, color = "gray35"),
    axis.title      = element_text(size = 9,   color = "gray25"),
    axis.text       = element_text(size = 8.5, color = "gray25"),
    panel.grid.minor = element_blank(),
    legend.position = "none"
  )

results <- list()  # collect tidy results (with CIs) for the CSV

# ── 1. atsusaka-kim-2025 — bias-corrected average ranks (rankingQ) ─────────────
# Instead of raw sample means, correct for random/inattentive responders using
# rankingQ::imprr_direct() (Atsusaka & Kim 2025's plug-in estimator). Random
# responders are detected via the anchor question with a known-correct ranking
# (anc_correct_identity), and survey weights (s_weight) are applied. The four
# item columns are relabelled to the app_identity_1..4 format imprr_direct
# expects (partisan=1, religious=2, gender=3, racial=4); the concatenated
# `ranking` column is the app_identity ranking string.
ak <- rd("atsusaka-kim-2025.csv")
ak_in <- ak %>%
  transmute(app_identity_1 = partisan, app_identity_2 = religious,
            app_identity_3 = gender,   app_identity_4 = racial,
            app_identity   = ranking,
            anc_correct_identity, s_weight)
ak_direct <- imprr_direct(
  data = ak_in, J = 4, main_q = "app_identity",
  anc_correct = "anc_correct_identity", weight = "s_weight",
  n_bootstrap = 200, seed = 123456
)
item_map <- c(app_identity_1 = "partisan", app_identity_2 = "religious",
              app_identity_3 = "gender",   app_identity_4 = "racial")
ak_means <- ak_direct$results %>%
  filter(qoi == "average rank") %>%
  transmute(item = unname(item_map[item]),
            mean_rank = mean, lo = lower, hi = upper) %>%
  arrange(mean_rank)
cat(sprintf("\n== atsusaka-kim-2025: bias-corrected avg ranks (rankingQ), 95%% CI; est. random responders = %.1f%% ==\n",
            100 * ak_direct$est_p_random$mean))
print(ak_means)
results$atsusaka <- ak_means %>%
  transmute(study = "atsusaka-kim-2025", group = item, statistic = "bias_corrected_mean_rank",
            value = round(mean_rank, 3), ci_lo = round(lo, 3), ci_hi = round(hi, 3))

lab_ak <- c(partisan = "Party", religious = "Religion",
            gender = "Gender", racial = "Race/ethnicity")
p1 <- ak_means %>%
  mutate(item = factor(lab_ak[item], levels = rev(lab_ak[item]))) %>%
  ggplot(aes(mean_rank, item)) +
  geom_point(size = 2) +
  geom_errorbar(aes(xmin = lo, xmax = hi), orientation = "y", width = 0,
                color = EBAR, linewidth = 0.5) +
  geom_text(aes(x = hi, label = sprintf("%.2f", mean_rank)),
            hjust = -0.25, size = 3, color = INK) +
  scale_x_continuous(limits = c(1, 4), breaks = 1:4, expand = expansion(c(0, 0))) +
  labs(title = "Atsusaka & Kim (2025)",
       subtitle = "Bias-corrected mean rank of each identity (1 = most important); 95% CI",
       x = "Mean rank", y = NULL) +
  base_theme

# ── 2. haas-lindstam-2023 — Figure 5: demand for Hindu vs Muslim leadership ────
# Replicates Haas & Lindstam (2023) Figure 5 from our standardized file. The file
# was reconstructed (2026-07-19) as a 3-item leadership ranking among Hindu
# respondents in Hindu-majority groups: `self` (the respondent), `hindu` (the
# Hindu partner, == the paper's DemandHH) and `muslim` (the Muslim partner, ==
# DemandHM). Values are now RANKS in the PRD convention (not the raw reverse-coded
# demand): 1 = most ideal leader (ranked First), 2 = Second, 3 = least ideal
# (Third). n = 367 completed rankings.
# treat coding (verified by matching IDs to the authors' analysis data and their
# recode_factor(Treat2 = "Exclusive", Treat3 = "Inclusive")):
#   0 = Neutral (control), 1 = Exclusive, 2 = Inclusive history.
#   Panel A (p2a): share ranking each partner First / Second / Third.
#   Panel B (p2b): pro-Hindu bias = muslim_rank - hindu_rank (+ = prefers the
#     Hindu partner as leader), by arm, as marginal means of lm(bias ~ treat)
#     with 95% CI (equivalent to the paper's ggemmeans() on the same model;
#     numerically identical to the old DemandHH - DemandHM since rank = 4 - demand).
hl <- rd("haas-lindstam-2023.csv") %>%
  filter(!is.na(hindu), !is.na(muslim)) %>%
  transmute(treat,
            hindu_partner  = hindu,     # rank of the Hindu partner (1 = First)
            muslim_partner = muslim)    # rank of the Muslim partner (1 = First)

# Panel A — share of respondents placing each partner First/Second/Third.
pos_lab <- c(`1` = "First", `2` = "Second", `3` = "Third")
haas_shares <- hl %>%
  pivot_longer(c(hindu_partner, muslim_partner),
               names_to = "partner", values_to = "val") %>%
  mutate(partner = recode(partner, hindu_partner = "Hindu partner",
                          muslim_partner = "Muslim partner"),
         pos = factor(pos_lab[as.character(val)],
                      levels = c("First", "Second", "Third"))) %>%
  count(partner, pos) %>%
  group_by(partner) %>%
  mutate(N = sum(n), p = n / N, pct = 100 * p, se = sqrt(p * (1 - p) / N),
         lo = 100 * pmax(0, p - Z * se), hi = 100 * (p + Z * se)) %>%
  ungroup()

# Panel B — treatment effect on pro-Hindu bias (marginal means + 95% CI).
arm_hl <- c(`0` = "Neutral", `1` = "Exclusive", `2` = "Inclusive")
hl$bias <- hl$muslim_partner - hl$hindu_partner   # rank space: + = Hindu ranked better
m_bias  <- lm(bias ~ factor(treat), data = hl)
haas_bias <- as.data.frame(
    predict(m_bias, newdata = data.frame(treat = factor(0:2)),
            interval = "confidence")) %>%
  transmute(arm = factor(arm_hl[as.character(0:2)], levels = arm_hl),
            mean = fit, lo = lwr, hi = upr)

cat("\n== haas-lindstam-2023 Fig. 5A: share ranking each partner (n = 367) ==\n")
print(haas_shares %>% select(partner, pos, pct))
cat("\n== haas-lindstam-2023 Fig. 5B: pro-Hindu bias by arm, 95% CI ==\n")
print(haas_bias)
results$haas <- bind_rows(
  haas_shares %>%
    transmute(study = "haas-lindstam-2023",
              group = paste0(partner, " / ", pos), statistic = "pct_ranked",
              value = round(pct, 1), ci_lo = round(lo, 1), ci_hi = round(hi, 1)),
  haas_bias %>%
    transmute(study = "haas-lindstam-2023",
              group = paste0(arm, " (arm)"), statistic = "pro_hindu_bias_mean",
              value = round(mean, 3), ci_lo = round(lo, 3), ci_hi = round(hi, 3))
)

# Current color scheme (blues from the palette above); not the paper's orange/green.
PARTNER <- c("Hindu partner" = "darkcyan", "Muslim partner" = "maroon")
p2a <- ggplot(haas_shares, aes(pos, p, fill = partner)) +
  geom_col(position = position_dodge(width = 0.72), width = 0.66, alpha = 0.9) +
  geom_text(aes(label = sprintf("%.2f", p)),
            position = position_dodge(width = 0.72), vjust = -0.5,
            size = 2.9, color = INK) +
  scale_fill_manual(values = PARTNER, name = NULL) +
  scale_y_continuous(limits = c(0, max(haas_shares$p) * 1.15),
                     expand = expansion(c(0, 0.02))) +
  labs(title = "Haas & Lindstam (2023)",
       subtitle = "Rank given to Hindu vs. Muslim partner",
       x = "Ranked position", y = "Proportion of respondents") +
  base_theme +
  theme(legend.position = "bottom", legend.text = element_text(size = 8),
        legend.key.size = unit(0.8, "lines"))

p2b <- ggplot(haas_bias, aes(arm, mean)) +
  geom_hline(yintercept = 0, color = "gray55", linewidth = 0.4) +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0, color = EBAR, linewidth = 0.5) +
  geom_point(size = 2.4, color = BLUE) +
  geom_text(aes(label = sprintf("%+.2f", mean)), hjust = -0.35, size = 2.9, color = INK) +
  scale_x_discrete(limits = c("Exclusive", "Neutral", "Inclusive"),
                   expand = expansion(add = c(0.5, 0.9))) +
  scale_y_continuous(expand = expansion(mult = 0.18)) +
  labs(title = "",
       subtitle = "Pro-Hindu bias by history arm",
       x = "History treatment", y = "Pro-Hindu bias") +
  base_theme

# ── 3. corstange-york-2018 — proportions of respondent clusters (Wald CI) ─────
cy <- rd("corstange-york-2018.csv")
FACT <- c("freesyrianarmy","syriangovernment","syrianislamistgroups",
          "foreignislamistgroups","kurdishgroups","hizbalah")
isl2 <- (cy$syrianislamistgroups == 2 & !is.na(cy$syrianislamistgroups)) |
        (cy$foreignislamistgroups == 2 & !is.na(cy$foreignislamistgroups))
fsa1 <- cy$freesyrianarmy == 1 & !is.na(cy$freesyrianarmy)
gov1 <- (cy$syriangovernment == 1 & !is.na(cy$syriangovernment)) |
        (cy$kurdishgroups     == 1 & !is.na(cy$kurdishgroups))
has_first <- rowSums(!is.na(cy[, FACT]) & cy[, FACT] == 1, na.rm = TRUE) > 0
cluster <- case_when(
  gov1          ~ "Government\nsupporters",
  fsa1 & !isl2  ~ "Islamist\noppositions",
  fsa1 &  isl2  ~ "Nationalist\noppositions",
  has_first     ~ "Other",
  TRUE          ~ NA_character_
)
ord_cy <- c("Government\nsupporters", "Islamist\noppositions", "Nationalist\noppositions", "Other")
cy_clust <- tibble(cluster) %>%
  filter(!is.na(cluster)) %>%
  count(cluster) %>%
  mutate(N = sum(n), p = n / N, pct = 100 * p, se = sqrt(p * (1 - p) / N),
         lo = 100 * (p - Z * se), hi = 100 * (p + Z * se),
         cluster = factor(cluster, levels = ord_cy)) %>%
  arrange(cluster)
cat("\n== corstange-york-2018: respondent cluster proportions, 95% CI ==\n")
print(cy_clust)
results$corstange <- cy_clust %>%
  transmute(study = "corstange-york-2018",
            group = str_replace_all(as.character(cluster), "\n", " "),
            statistic = "pct_respondents",
            value = round(pct, 1), ci_lo = round(lo, 1), ci_hi = round(hi, 1))

p3 <- ggplot(cy_clust, aes(cluster, pct)) +
  geom_col(fill = BLUE, width = 0.72, alpha = 0.5) +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0, color = EBAR, linewidth = 0.5) +
  geom_point(size = 2) +
  geom_text(aes(y = hi, label = sprintf("%.1f%%", pct)), vjust = -0.7, size = 3, color = INK) +
  scale_y_continuous(limits = c(0, max(cy_clust$hi) * 1.15), expand = expansion(c(0, 0.02))) +
  labs(title = "Corstange & York (2018)",
       subtitle = "Share of refugees in each ranking-defined cluster; 95% CI",
       x = NULL, y = "% of respondents") +
  base_theme


# ── 4. krupnikov-levine-2019 — % ranking health first, by arm (Wald CI) ─────────
kl <- rd("krupnikov-levine-2019.csv")
kl_top1 <- kl %>%
  filter(!is.na(treat), !is.na(health_rank1)) %>%
  group_by(treat) %>%
  summarise(p = mean(health_rank1 == 1), n = n(), .groups = "drop") %>%
  mutate(se = sqrt(p * (1 - p) / n),
         pct = 100 * p, lo = 100 * (p - Z * se), hi = 100 * (p + Z * se))
arm_kl <- c(`0` = "Control", `1` = "Human\ninterest", `2` = "Stats:\n%",
            `3` = "Stats:\nN", `4` = "Stats:\nN+denom")
cat("\n== krupnikov-levine-2019: % ranking health care first, by arm, 95% CI ==\n")
print(kl_top1)
results$krupnikov <- kl_top1 %>%
  transmute(study = "krupnikov-levine-2019",
            group = str_replace_all(arm_kl[as.character(treat)], "\n", " "),
            statistic = "pct_health_first",
            value = round(pct, 1), ci_lo = round(lo, 1), ci_hi = round(hi, 1))

p4 <- kl_top1 %>%
  mutate(arm = factor(arm_kl[as.character(treat)], levels = arm_kl)) %>%
  ggplot(aes(arm, pct)) +
  geom_col(fill = BLUE, width = 0.72, alpha = 0.5) +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0, color = EBAR, linewidth = 0.5) +
  geom_point(size = 2) +
  geom_text(aes(y = hi, label = sprintf("%.1f%%", pct)), vjust = -0.7, size = 3, color = INK) +
  scale_y_continuous(limits = c(0, max(kl_top1$hi) * 1.15), expand = expansion(c(0, 0.02))) +
  labs(title = "Krupnikov & Levine (2019)",
       subtitle = "% ranking health care first, by evidence format; 95% CI",
       x = NULL, y = "% ranking health 1st") +
  base_theme


# ── Record results table ──────────────────────────────────────────────────────
res_tbl <- bind_rows(results)
write_csv(res_tbl, here("output", "replication_results.csv"))
cat(sprintf("\n-> output/replication_results.csv  (%d rows)\n", nrow(res_tbl)))

# ── Combined figure ───────────────────────────────────────────────────────────
# 2x2 layout (p1 | p2) / (p3 | p4); the Haas & Lindstam cell (p2) is itself the
# two Figure 5 panels (p2a | p2b) nested side by side.
p2  <- p2a | p2b
fig <- (p1 | p2a) / (p3 | p4)

ggsave(here("output", "replication_findings.pdf"), fig, width = 10, height = 8)
ggsave(here("output", "replication_findings.png"), fig, width = 10, height = 8,
       dpi = 200, device = ragg::agg_png, bg = "white")
cat("-> output/replication_findings.pdf\n-> output/replication_findings.png\n")
