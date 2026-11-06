# ======= Underemployment (sousempl) before and after the reform ===============
# Share underemployed by indep_type, using the INSEE definition (sousempl in 1, 2, 3).
# 2016-17 vs 2018-19, weights extri.
# ==============================================================================

cat("Starting EDA: underemployment share by indep_type, pre vs post reform...\n")

# ======= 1. Compute weighted shares ============================================

reform_date <- as.Date("2018-01-01")
win_start   <- as.Date("2016-01-01")
win_end     <- as.Date("2019-12-31")

# Pre-filter once : exclude no-agriculture restriction is left as in original
# (the script wasn't applying it before; not adding it now to avoid scope creep).
base <- df_arrow |>
  filter(
    acteu %in% ACTEU_FILTER,
    !is.na(age), age >= 15L, age < 65L,
    date >= win_start, date <= win_end,
    !is.na(extri)
  ) |>
  mutate(
    period        = if_else(date < reform_date, "Pre-reform (2016\u201317)",
                                                "Post-reform (2018\u201319)"),
    underemployed = as.integer(!is.na(sousempl) & sousempl %in% c(1L, 2L, 3L))
  )

# Non-exclusive state membership: Wage + Independent and Independent only are
# BROAD (OR with their micro_type sibling), so Wage + Micro is a subset of Wage + Independent
# and Micro only is a subset of Independent only by construction. Wage + Micro and Micro
# only are also reported as separate bars (sub-distributions).
shares <- bind_rows(
  base |> filter(!is.na(indep_type), indep_type == "Wage only") |>
    mutate(type = "Wage only"),
  base |> filter(!is.na(indep_type), indep_type == "Wage + Wage") |>
    mutate(type = "Wage + Wage"),
  base |> filter(
    (!is.na(indep_type) & indep_type == "Wage + Independent") |
    (!is.na(micro_type) & micro_type == "Wage + Micro")
  ) |> mutate(type = "Wage + Independent"),
  base |> filter(!is.na(micro_type), micro_type == "Wage + Micro") |>
    mutate(type = "Wage + Micro"),
  base |> filter(
    (!is.na(indep_type) & indep_type == "Independent only") |
    (!is.na(micro_type) & micro_type == "Micro only")
  ) |> mutate(type = "Independent only"),
  base |> filter(!is.na(micro_type), micro_type == "Micro only") |>
    mutate(type = "Micro only"),
  base |> filter(!is.na(indep_type), indep_type == "Independent + Wage") |>
    mutate(type = "Independent + Wage"),
  base |> filter(!is.na(indep_type), indep_type == "Independent + Independent") |>
    mutate(type = "Independent + Independent")
) |>
  group_by(type, period) |>
  summarise(
    share_pct = weighted.mean(underemployed, extri, na.rm = TRUE) * 100,
    n_obs     = n(),
    .groups   = "drop"
  ) |>
  rename(indep_type = type) |>
  mutate(
    period = factor(period,
                    levels = c("Pre-reform (2016\u201317)", "Post-reform (2018\u201319)"))
  )

cat(sprintf("   Categories: %d | Period×type cells: %d\n",
            n_distinct(shares$indep_type), nrow(shares)))
print(as.data.frame(shares[, c("indep_type", "period", "share_pct", "n_obs")]),
      row.names = FALSE)

# ======= 2. Plot ===============================================================

# Shorten labels for readability on x-axis
# Order: micro variants placed next to their broad parent for direct visual
# comparison. Wage + Independent and Independent only are broad; Wage + Micro
# and Micro only are sub-distributions plotted separately.
label_map <- c(
  "Wage only"                  = "Wage\nonly",
  "Wage + Wage"                = "Wage +\nWage",
  "Wage + Independent"         = "Wage +\nIndep.\n(broad)",
  "Wage + Micro"               = "Wage +\nMicro",
  "Independent only"           = "Indep.\nonly\n(broad)",
  "Micro only"                 = "Micro\nonly",
  "Independent + Wage"         = "Indep. +\nWage",
  "Independent + Independent"  = "Indep. +\nIndep."
)

shares <- shares |>
  mutate(type_label = factor(label_map[as.character(indep_type)],
                             levels = label_map))

p <- ggplot(shares, aes(x = type_label, y = share_pct, fill = period)) +
  geom_col(position = position_dodge(width = 0.7), width = 0.65, alpha = 0.9) +
  geom_text(aes(label = sprintf("%.1f%%", share_pct)),
            position = position_dodge(width = 0.7),
            vjust = -0.4, size = 3.0) +
  scale_fill_manual(values = c("Pre-reform (2016\u201317)"  = "#377EB8",
                               "Post-reform (2018\u201319)" = "#E41A1C")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12)),
                     labels = scales::label_number(suffix = "%")) +
  labs(
    title    = "Share of underemployed workers by pluriactivity type",
    subtitle = "Pre vs post 2018-Q1 reform (sousempl \u2208 {1,2,3}: INSEE sous-emploi definition)",
    x        = NULL,
    y        = "Share underemployed (%)",
    fill     = NULL,
    caption  = paste0(
      "Sample: acteu = 1, age \u2265 15, 2016-Q1 to 2019-Q4. Weighted by extri.\n",
      "Wage + Independent and Independent only are BROAD: include Wage + Micro and Micro only respectively. ",
      "Wage + Micro and Micro only are also shown as sub-distributions.\n",
      "Underemployed = sousempl \u2208 {1,2,3} (INSEE sous-emploi: part-time wanting more hours",
      " or technical unemployment). Reform: 2018-Q1."
    )
  ) +
  theme_minimal() +
  theme(
    plot.title       = element_text(face = "bold", size = 14),
    plot.subtitle    = element_text(size = 11),
    plot.caption     = element_text(hjust = 0, size = 8),
    legend.position  = "top",
    axis.text.x      = element_text(size = 10, lineheight = 1.1),
    axis.text.y      = element_text(size = 10),
    panel.grid.major.x = element_blank(),
    panel.background = element_rect(fill = "white", color = NA),
    plot.background  = element_rect(fill = "white", color = NA)
  )

out_g <- file.path(output_dir, "graph_underemployment_by_indep_type.png")
ggsave(out_g, plot = p, width = 11, height = 6, dpi = 300)
cat(paste0("   Graph: ", basename(out_g), "\n"))

cat("========================================\n")
cat("EDA: underemployment by indep_type \u2014 completed!\n")
cat("========================================\n")
