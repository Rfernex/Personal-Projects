# ======= Main wage: W vs Wage + SE vs Wage + Micro ============================
# Density of gross monthly main wage (salmee_gross) in the three states.
# 2016-2020, log scale, weights extri.
# ==============================================================================

cat("Generating wage-distribution comparison (W vs Wage + SE vs Wage + Micro)...\n")

bw_start <- as.Date("2016-01-01")
bw_end   <- as.Date("2020-12-31")

state_levels <- c("W", "Wage + SE", "Wage + Micro")
state_colors <- c(W = "#4DAF4A", `Wage + SE` = "#984EA3", `Wage + Micro` = "#FF7F00")

wage_state <- df_arrow |>
  filter(
    acteu %in% ACTEU_FILTER,
    age >= 15, age < 65,
    date >= bw_start, date <= bw_end,
    coalesce(nafg010n, "")     != "AZ",
    coalesce(nafg010pro2n, "") != "AZ",
    !is.na(salmee_gross), salmee_gross > 0, salmee < 9999998,
    !is.na(extri)
  ) |>
  mutate(state = case_when(
    !is.na(micro_type) & micro_type == "Wage + Micro"       ~ "Wage + Micro",
    !is.na(indep_type) & indep_type == "Wage + Independent" ~ "Wage + SE",
    !is.na(micro_type) & micro_type == "Wage only"          ~ "W",
    !is.na(indep_type) & indep_type == "Wage only"          ~ "W",
    TRUE                                                     ~ NA_character_
  )) |>
  filter(!is.na(state)) |>
  mutate(state = factor(state, levels = state_levels))

n_state <- wage_state |>
  group_by(state) |>
  summarise(n = n(), .groups = "drop")

state_lab <- setNames(
  paste0(n_state$state, " (n=", format(n_state$n, big.mark = ","), ")"),
  n_state$state
)

cat("   Sample sizes:\n")
for (i in seq_len(nrow(n_state))) {
  cat(sprintf("     %s\n", state_lab[as.character(n_state$state[i])]))
}

# Normalize weights within state
wage_state <- wage_state |>
  group_by(state) |>
  mutate(w = extri / sum(extri)) |>
  ungroup() |>
  mutate(state_lab = factor(state_lab[as.character(state)],
                            levels = state_lab[state_levels]))

lvl_colors <- setNames(state_colors[state_levels], state_lab[state_levels])

p <- ggplot(wage_state,
            aes(x = salmee_gross, color = state_lab,
                fill = state_lab, weight = w)) +
  geom_density(alpha = 0.18, linewidth = 0.9, adjust = 1.1) +
  scale_x_log10(
    labels = scales::label_number(big.mark = ",", suffix = "€"),
    breaks = c(500, 1000, 1500, 2000, 3000, 5000, 10000, 20000)
  ) +
  scale_color_manual(values = lvl_colors) +
  scale_fill_manual(values  = lvl_colors) +
  labs(
    title    = "Primary wage distribution: W vs Wage + SE vs Wage + Micro",
    subtitle = "Monthly gross primary wage (salmee_gross), 2016-Q1 to 2020-Q4",
    x        = "Monthly gross primary wage (€, log scale)",
    y        = "Weighted density",
    color    = NULL, fill = NULL,
    caption  = "Weighted by extri. acteu=1, age 15-64, no agriculture (primary or secondary)."
  ) +
  theme_minimal() +
  theme(
    plot.title       = element_text(face = "bold", size = 14),
    plot.caption     = element_text(hjust = 0, size = 8),
    legend.position  = "bottom",
    panel.background = element_rect(fill = "white", color = NA),
    plot.background  = element_rect(fill = "white", color = NA)
  )

print(p)
out <- file.path(output_dir, "graph_wage_dist_w_vs_wse_wmicro.png")
ggsave(out, plot = p, width = 11, height = 7, dpi = 300)
cat(paste0("Saved: ", out, "\n"))
cat("Wage-distribution comparison completed!\n")
