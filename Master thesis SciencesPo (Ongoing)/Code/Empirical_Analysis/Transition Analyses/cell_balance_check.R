# ============================================================
# Gender × Education cell balance check (2016Q1–2017Q4)
# ============================================================
# 10 cells: 2 genders × 5 education groups (educ4 + NonRens)
# Reports N, shares of the 4 indep_type categories, 95% CI for
# Independent only (SE) and Wage + Independent (WSE) shares.
# ============================================================

suppressPackageStartupMessages({
  library(arrow)
  library(dplyr)
  library(tidyr)
  library(ggplot2)
})

parquet_path <- "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Data (CONFIDENTIAL)/EEmploi_2002_2013/eec2010_2024.parquet"
out_dir <- output_dir  # set by main.R variant loop
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

# ── Load ─────────────────────────────────────────────────────────────────────
raw <- open_dataset(parquet_path, format = "parquet") |>
  rename(trimester = trim, individual = noi, household = ident) |>
  select(annee, trimester, plract, uneprof, stc, statuts2, statuts3, statuts4,
         nbtemp, sexe, dip, household, individual) |>
  mutate(date = as.Date(paste0(annee, "-", (trimester - 1) * 3 + 1, "-01"))) |>
  filter(date >= as.Date("2016-01-01"), date <= as.Date("2017-10-01")) |>
  collect() |>
  mutate(dip = case_when(is.na(dip) | dip == 0 ~ "", TRUE ~ sprintf("%.0f", dip))) |>
  mutate(individual_id = paste0(household, "_", individual))

# ── Patch dip from QC files (all obs are 2016-2017) ──────────────────────────
qc_dir <- dirname(parquet_path)
qc_dip <- bind_rows(
  open_dataset(file.path(qc_dir, "qc2016.parquet")) |>
    select(ident, noi, annee, trim, dip) |> collect(),
  open_dataset(file.path(qc_dir, "qc2017.parquet")) |>
    select(ident, noi, annee, trim, dip) |> collect()
) |>
  mutate(
    noi   = as.double(noi),
    annee = as.double(annee),
    trim  = as.double(trim),
    dip   = if_else(dip == "In", "", dip)
  ) |>
  rename(household = ident, individual = noi, trimester = trim, dip_qc = dip)

raw <- raw |>
  left_join(qc_dip, by = c("household", "individual", "annee", "trimester")) |>
  mutate(dip = coalesce(dip_qc, dip)) |>
  select(-dip_qc)

# ── Classify ─────────────────────────────────────────────────────────────────
target_states <- c("Wage only", "Wage + Wage", "Independent only", "Wage + Independent")

df <- raw |>
  mutate(
    indep_type = case_when(
      stc %in% c(2L, 4L)                                                      ~ NA_character_,
      !is.na(statuts2) & statuts2 %in% c(2L, 4L)                             ~ NA_character_,
      !is.na(statuts3) | !is.na(statuts4)                                     ~ NA_character_,
      stc == 3 & plract == 2                                                   ~ "Wage only",
      stc == 1 & plract == 2                                                   ~ "Independent only",
      plract == 1 & stc == 3 & uneprof == 2 & statuts2 == 1L                 ~ "Wage + Independent",
      plract == 1 & stc == 3 & uneprof == 2 & statuts2 == 3L                 ~ "Wage + Wage",
      plract == 1 & stc == 3 & uneprof == 1 & nbtemp %in% c(2L, 3L)         ~ "Wage + Wage",
      plract == 1 & stc == 1 & uneprof == 2 & statuts2 == 1L                 ~ "Independent + Independent",
      plract == 1 & stc == 1 & uneprof == 2 & statuts2 == 3L                 ~ "Independent + Wage",
      TRUE                                                                     ~ NA_character_
    ),
    educ4 = case_when(
      dip %in% c("10","12","21","22") ~ "High",
      dip %in% c("30","31","32","33") ~ "UpperInterm",
      dip %in% c("41","42","43","44") ~ "UpperSec",
      dip %in% c("50","60","70","71") ~ "LowerSec",
      TRUE                            ~ "NonRens"
    ),
    gender = if_else(sexe == 2L, "Female", "Male")
  ) |>
  filter(indep_type %in% target_states) |>
  mutate(
    cell = paste0(gender, " / ", educ4),
    indep_type = factor(indep_type, levels = target_states)
  )

# ── Cell statistics ───────────────────────────────────────────────────────────
cell_stats <- df |>
  group_by(cell, indep_type) |>
  summarise(n_cat = n(), .groups = "drop") |>
  group_by(cell) |>
  mutate(N = sum(n_cat), share = n_cat / N) |>
  ungroup() |>
  select(cell, indep_type, N, share) |>
  pivot_wider(names_from = indep_type, values_from = share, values_fill = 0) |>
  rename(
    share_W   = `Wage only`,
    share_WW  = `Wage + Wage`,
    share_SE  = `Independent only`,
    share_WSE = `Wage + Independent`
  ) |>
  mutate(
    CI_low_SE   = share_SE  - 1.96 * sqrt(share_SE  * (1 - share_SE)  / N),
    CI_high_SE  = share_SE  + 1.96 * sqrt(share_SE  * (1 - share_SE)  / N),
    CI_low_WSE  = share_WSE - 1.96 * sqrt(share_WSE * (1 - share_WSE) / N),
    CI_high_WSE = share_WSE + 1.96 * sqrt(share_WSE * (1 - share_WSE) / N)
  ) |>
  arrange(desc(share_SE))

# ── Summary table ─────────────────────────────────────────────────────────────
cat("\n=== Cell balance: gender × education (2016Q1–2017Q4) ===\n\n")
print(
  cell_stats |>
    select(cell, N, share_W, share_WW, share_SE, share_WSE, CI_low_SE, CI_high_SE) |>
    mutate(across(where(is.double), \(x) round(x, 4))),
  n = Inf
)

# ── Coefficient of variation ──────────────────────────────────────────────────
cv_SE  <- sd(cell_stats$share_SE)  / mean(cell_stats$share_SE)
cv_WSE <- sd(cell_stats$share_WSE) / mean(cell_stats$share_WSE)
cat(sprintf("\nCoefficient of variation (SD/mean):\n  SE  share: %.3f\n  WSE share: %.3f\n\n", cv_SE, cv_WSE))

# ── Chart ─────────────────────────────────────────────────────────────────────
plot_df <- cell_stats |>
  select(cell, share_SE, CI_low_SE, CI_high_SE, share_WSE, CI_low_WSE, CI_high_WSE) |>
  pivot_longer(
    cols = -cell,
    names_to  = c(".value", "type"),
    names_pattern = "(share|CI_low|CI_high)_(SE|WSE)"
  ) |>
  mutate(
    type = factor(type, levels = c("SE", "WSE"),
                  labels = c("Independent only", "Wage + Independent")),
    cell = factor(cell, levels = cell_stats$cell)  # ordered by SE share
  )

p <- ggplot(plot_df, aes(x = cell, y = share, colour = type)) +
  geom_pointrange(
    aes(ymin = CI_low, ymax = CI_high),
    position = position_dodge(width = 0.5),
    size = 0.4
  ) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 0.1)) +
  scale_colour_manual(values = c("Independent only" = "#1b7837",
                                 "Wage + Independent" = "#762a83")) +
  labs(
    title  = "Independent and Wage+Independent shares by gender × education cell",
    subtitle = "2016Q1–2017Q4 pooled — 95% CI (normal approximation)",
    x = "Cell (ordered by Independent share, descending)",
    y = "Share of observations",
    colour = NULL
  ) +
  theme_bw(base_size = 10) +
  theme(
    axis.text.x  = element_text(angle = 40, hjust = 1, size = 8),
    legend.position = "top",
    panel.grid.minor = element_blank()
  )

chart_path <- file.path(out_dir, "cell_balance_check.pdf")
ggsave(chart_path, p, width = 10, height = 5)
cat("Chart saved:", chart_path, "\n")