# ======= Pluriactivity rate by occupation group ===============================
# Share of workers holding more than one job, by quarter, among three groups:
# anyone with a micro job, anyone with an independent job, and wage-only workers.
# Micro is a subset of independent. Output: graph_pluriactivity_among_micro.png
# ==============================================================================

cat("Starting EDA: pluriactivity rate (Micro vs Indep vs Wage)...\n")

reform_date <- as.Date("2018-01-01")
plot_start  <- as.Date("2015-01-01")
plot_end    <- as.Date("2021-12-31")

micro_categories <- c("Micro only", "Wage + Micro", "Micro + Wage", "Micro + Micro")
indep_categories <- c("Independent only", "Wage + Independent",
                      "Independent + Independent", "Independent + Wage")
wage_categories  <- c("Wage only", "Wage + Wage")

# Build a person-quarter-level data frame with (date, group, plract, extri).
build_group <- function(d, classifier_col, group_categories, group_label) {
  d |>
    filter(.data[[classifier_col]] %in% group_categories,
           !is.na(plract), plract %in% c(1L, 2L),
           !is.na(extri)) |>
    transmute(date,
              plract,
              extri,
              group = group_label)
}

base <- df_arrow |>
  filter(acteu %in% ACTEU_FILTER,
         age >= 15L, age < 65L,
         date >= plot_start, date <= plot_end)

micro_df <- build_group(base, "micro_type", micro_categories, "Micro (any position)")
indep_df <- build_group(base, "indep_type", indep_categories, "Independent (any position)")
wage_df  <- build_group(base, "indep_type", wage_categories,  "Wage workers (all jobs wage)")

panel <- bind_rows(micro_df, indep_df, wage_df) |>
  group_by(date, group) |>
  summarise(
    total       = sum(extri),
    pluriactive = sum(extri[plract == 1L]),
    n_obs       = n(),
    .groups     = "drop"
  ) |>
  mutate(
    share_pluri = pluriactive / total * 100,
    group       = factor(group,
                         levels = c("Wage workers (all jobs wage)",
                                    "Independent (any position)",
                                    "Micro (any position)"))
  ) |>
  arrange(group, date)

cat("\n  Mean pluriactivity rate by group, pre vs post 2018-Q1:\n")
panel |>
  mutate(period = if_else(date < reform_date, "Pre", "Post")) |>
  group_by(group, period) |>
  summarise(mean_share = mean(share_pluri), .groups = "drop") |>
  print()

group_colors <- c(
  "Wage workers (all jobs wage)" = "#377EB8",
  "Independent (any position)"   = "#4DAF4A",
  "Micro (any position)"         = "#E41A1C"
)

p <- ggplot(panel, aes(x = date, y = share_pluri,
                       color = group, group = group)) +
  geom_line(linewidth = 0.95) +
  geom_point(size = 1.6, alpha = 0.85) +
  geom_vline(xintercept = reform_date, linetype = "dashed",
             color = "black", linewidth = 0.6) +
  annotate("text", x = reform_date, y = max(panel$share_pluri, na.rm = TRUE),
           label = "Reform 2018-Q1", hjust = -0.05, vjust = 1.2,
           color = "black", size = 3.4, fontface = "italic") +
  scale_color_manual(values = group_colors) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y",
               minor_breaks = "3 months") +
  scale_y_continuous(
    labels = scales::label_percent(scale = 1, suffix = "%"),
    expand = expansion(mult = c(0.04, 0.10))
  ) +
  labs(
    title    = "Pluriactivity rate by occupation group",
    subtitle = "Share of workers with more than one job (plract == 1), quarterly. Weighted by extri.",
    x = "Quarter",
    y = "Share with multiple jobs",
    color = NULL,
    caption = paste0(
      "Micro: micro_type in {Micro only, Wage+Micro, Micro+Wage, Micro+Micro}. ",
      "Independent: indep_type in {Independent only, Wage+Independent, ",
      "Independent+Independent, Independent+Wage}.\n",
      "Wage: indep_type in {Wage only, Wage + Wage}. ",
      "Source: EEC. Sample: acteu in ACTEU_FILTER, age in [15, 65). AZ-sector observations excluded."
    )
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title       = element_text(face = "bold"),
    plot.subtitle    = element_text(size = 9),
    plot.caption     = element_text(hjust = 0, size = 8),
    legend.position  = "top",
    panel.grid.minor = element_line(color = "grey92"),
    panel.background = element_rect(fill = "white", color = NA),
    plot.background  = element_rect(fill = "white", color = NA)
  )

out_path <- file.path(output_dir, "graph_pluriactivity_among_micro.png")
ggsave(out_path, plot = p, width = 11, height = 5.8, dpi = 300)
cat(paste0("   Graph: ", basename(out_path), "\n"))
