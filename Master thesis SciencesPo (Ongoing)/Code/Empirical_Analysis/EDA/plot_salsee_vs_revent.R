# === Distribution: salsee (Wage+Independent) vs revent (Independent only) =====
#
# Requested: compare the distribution of secondary independent earnings
#   (salsee) for Wage + Independent workers against the distribution of
#   entrepreneurial revenue (revent) for Independent only workers.
#
# revent is reported in ANNUAL brackets (codes A..J); salsee is CONTINUOUS and
# MONTHLY. To place both on a common axis we annualize salsee (x12, gross) and
# bin it into the exact revent brackets, then plot weighted shares as dodged
# bars. This makes the two distributions directly comparable bracket-by-bracket.
#
# Sample : rga == 1, acteu == 1, age in [15,65). Weights: extridf.
# Output : Output/salsee_salmee_correlation/plot_salsee_vs_revent.png
# Self-contained: loads parquet and rebuilds the variables it needs.
# =============================================================================

cat("========================================\n")
cat("salsee (Wage+Indep) vs revent (Indep only)\n")
cat("========================================\n\n")

if (!require("pacman")) install.packages("pacman")
pacman::p_load(arrow, dplyr, ggplot2, scales, tidyr)

script_dir <- "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Empirical_Analysis"
parquet_path <- "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Data (CONFIDENTIAL)/EEmploi_2002_2013/eec2010_2024.parquet"
analysis_start_date <- as.Date("2014-04-01")

output_dir <- file.path(script_dir, "Output", "salsee_salmee_correlation")
if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

# -----------------------------------------------------------------------------
# 1. Load + rebuild classification / gross-up (minimal)
# -----------------------------------------------------------------------------
cat("[1/3] Reading parquet...\n")

df <- open_dataset(parquet_path, format = "parquet") |>
  rename(trimester = trim, individual = noi, household = ident) |>
  select(
    annee, trimester, household, individual, extridf, rga, acteu, age,
    nafg010n, nafg010pro2n, typsal, typsec, salmee, salsee, revent,
    autoentb, autoentc, statuts2, statuts3, statuts4, stc, plract,
    autoent, autoenta, uneprof, nbtemp
  ) |>
  collect() |>
  mutate(date = as.Date(paste0(annee, "-", (trimester - 1) * 3 + 1, "-01"))) |>
  filter(date >= analysis_start_date)

cat(sprintf("      rows loaded: %s\n", format(nrow(df), big.mark = ",")))

cat("[2/3] Building classification + gross-up...\n")

df <- df |>
  mutate(
    indep_type = factor(case_when(
      stc %in% c(2L, 4L)                                           ~ NA_character_,
      !is.na(statuts2) & statuts2 %in% c(2L, 4L)                   ~ NA_character_,
      !is.na(statuts3) | !is.na(statuts4)                          ~ NA_character_,
      stc == 3 & plract == 2                                       ~ "Wage only",
      stc == 1 & plract == 2                                       ~ "Independent only",
      plract == 1 & stc == 3 & uneprof == 2 & statuts2 == 1       ~ "Wage + Independent",
      plract == 1 & stc == 3 & uneprof == 2 & statuts2 == 3       ~ "Wage + Wage",
      plract == 1 & stc == 3 & uneprof == 1 & nbtemp %in% c(2L,3L)~ "Wage + Wage",
      plract == 1 & stc == 1 & uneprof == 2 & statuts2 == 1       ~ "Independent + Independent",
      plract == 1 & stc == 1 & uneprof == 2 & statuts2 == 3       ~ "Independent + Wage",
      TRUE ~ NA_character_
    ), levels = c("Wage only", "Independent only", "Wage + Wage",
                  "Wage + Independent", "Independent + Wage",
                  "Independent + Independent")),
    micro_type = factor(case_when(   # only needed for the salsee gross-up rule
      !is.na(autoentb) | !is.na(autoentc)                          ~ NA_character_,
      !is.na(statuts3) | !is.na(statuts4)                          ~ NA_character_,
      stc == 3 & plract == 2                                       ~ "Wage only",
      autoent == 1 & plract == 2                                   ~ "Micro only",
      plract == 1 & stc == 3 & autoenta == 1                       ~ "Wage + Micro",
      plract == 1 & stc == 3 & uneprof == 2 & statuts2 == 3       ~ "Wage + Wage",
      plract == 1 & stc == 3 & uneprof == 1 & nbtemp %in% c(2L,3L)~ "Wage + Wage",
      plract == 1 & autoent == 1 & autoenta == 1                   ~ "Micro + Micro",
      plract == 1 & autoent == 1 & statuts2 == 3                   ~ "Micro + Wage",
      TRUE ~ NA_character_
    ), levels = c("Wage only", "Micro only", "Wage + Wage", "Wage + Micro",
                  "Micro + Wage", "Micro + Micro"))
  )

az_drop <- (df$nafg010n %in% "AZ") | (df$nafg010pro2n %in% "AZ")
df <- df |>
  mutate(
    indep_type = factor(if_else(az_drop, NA_character_, as.character(indep_type)),
                        levels = levels(indep_type)),
    micro_type = factor(if_else(az_drop, NA_character_, as.character(micro_type)),
                        levels = levels(micro_type))
  )

df <- df |>
  mutate(
    salsee_gross = case_when(
      is.na(salsee)                                          ~ NA_real_,
      typsec == 1L & !is.na(micro_type) &
        micro_type %in% c("Wage + Micro", "Micro only",
                          "Micro + Wage", "Micro + Micro")  ~ salsee * 1.24,
      typsec == 1L & !is.na(indep_type) &
        indep_type %in% c("Wage + Independent", "Independent only",
                          "Independent + Wage",
                          "Independent + Independent")       ~ salsee * 1.25,
      typsec == 1L & ((!is.na(indep_type) & indep_type == "Wage + Wage") |
                      (!is.na(micro_type) & micro_type == "Wage + Wage")) ~ salsee * 1.20,
      typsec == 1L                                           ~ salsee * 1.25,
      TRUE                                                   ~ salsee
    )
  )

# -----------------------------------------------------------------------------
# 2. Build a common bracket distribution
# -----------------------------------------------------------------------------
cat("[3/3] Binning + plotting...\n")

# revent brackets (annual euros). Edges chosen to reproduce the official codes.
brk_levels <- c("A","B","C","D","E","F","G","H","I","J")
brk_labels <- c(A="<6k", B="6-10k", C="10-15k", D="15-20k", E="20-25k",
                F="25-30k", G="30-35k", H="35-50k", I="50-100k", J=">=100k")
brk_edges  <- c(-Inf, 6000, 10000, 15000, 20000, 25000, 30000, 35000,
                50000, 100000, Inf)

base_filter <- function(d) {
  d |> filter(rga == 1L, acteu == 1L, age >= 15L, age < 65L, !is.na(extridf))
}

# --- salsee (Wage + Independent): annualize x12, bin into revent brackets -----
sal <- df |>
  base_filter() |>
  filter(!is.na(indep_type), indep_type == "Wage + Independent",
         !is.na(salsee_gross), salsee_gross > 0, salsee < 9999998) |>
  mutate(
    annual = salsee_gross * 12,
    bracket = cut(annual, breaks = brk_edges, labels = brk_levels, right = FALSE)
  ) |>
  group_by(bracket) |>
  summarise(w = sum(extridf), .groups = "drop") |>
  mutate(share = w / sum(w) * 100,
         series = "salsee x12, Wage + Independent\n(secondary earnings, gross)")
n_sal <- df |> base_filter() |>
  filter(!is.na(indep_type), indep_type == "Wage + Independent",
         !is.na(salsee_gross), salsee_gross > 0, salsee < 9999998) |> nrow()

# --- revent (Independent only) ------------------------------------------------
rev <- df |>
  base_filter() |>
  filter(!is.na(indep_type), indep_type == "Independent only",
         !is.na(revent), revent %in% brk_levels) |>
  mutate(bracket = factor(revent, levels = brk_levels)) |>
  group_by(bracket) |>
  summarise(w = sum(extridf), .groups = "drop") |>
  mutate(share = w / sum(w) * 100,
         series = "revent, Independent only\n(annual entrepreneurial revenue)")
n_rev <- df |> base_filter() |>
  filter(!is.na(indep_type), indep_type == "Independent only",
         !is.na(revent), revent %in% brk_levels) |> nrow()

cat(sprintf("      Wage+Independent salsee n = %s | Independent only revent n = %s\n",
            format(n_sal, big.mark = ","), format(n_rev, big.mark = ",")))

# Combine; ensure every bracket present for both series (fill 0).
plot_df <- bind_rows(sal, rev) |>
  mutate(bracket = factor(bracket, levels = brk_levels)) |>
  complete(bracket, series, fill = list(share = 0)) |>
  mutate(bracket_lab = factor(brk_labels[as.character(bracket)],
                              levels = unname(brk_labels)))

series_levels <- c("revent, Independent only\n(annual entrepreneurial revenue)",
                   "salsee x12, Wage + Independent\n(secondary earnings, gross)")
plot_df$series <- factor(plot_df$series, levels = series_levels)
pal <- setNames(c("#4393C3", "#D6604D"), series_levels)

p <- ggplot(plot_df, aes(x = bracket_lab, y = share, fill = series)) +
  geom_col(position = position_dodge(width = 0.75), width = 0.7, alpha = 0.9) +
  scale_fill_manual(values = pal) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
  labs(
    title    = "Annual income distribution: secondary independent earnings vs entrepreneurial revenue",
    subtitle = "Wage + Independent (salsee, monthly x12) vs Independent only (revent), common annual brackets",
    x = "Annual income bracket (€)",
    y = "Weighted share within group (%)",
    fill = NULL,
    caption = paste0(
      "First-wave observations (rga = 1), acteu = 1, age 15-64. Weights: extridf. Period: 2014-Q2 onward.\n",
      "salsee annualized as monthly gross x12 and binned into the official revent brackets; ",
      "revent uses reported brackets (codes 8/9 = refusal/don't know excluded).\n",
      "Wage+Independent salsee n = ", format(n_sal, big.mark = ","),
      " | Independent only revent n = ", format(n_rev, big.mark = ","),
      ". Note: salsee is a secondary (part-time) activity; revent is the main activity of full-time independents."
    )
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title       = element_text(face = "bold", size = 13),
    plot.subtitle    = element_text(size = 10),
    plot.caption     = element_text(hjust = 0, size = 7.5),
    axis.text.x      = element_text(angle = 35, hjust = 1),
    legend.position  = "bottom",
    panel.background = element_rect(fill = "white", color = NA),
    plot.background  = element_rect(fill = "white", color = NA)
  )

out_png <- file.path(output_dir, "plot_salsee_vs_revent.png")
ggsave(out_png, plot = p, width = 11, height = 6.5, dpi = 300)
cat(paste0("   Saved: ", out_png, "\n"))

cat("\n========================================\n")
cat("Done.\n")
cat("========================================\n")
