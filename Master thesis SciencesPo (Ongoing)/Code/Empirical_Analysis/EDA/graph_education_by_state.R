# ======= Education by occupational state ======================================
# Education shares within W, WW, Wage + SE, SE, Wage + Micro and Micro only.
# 2016-2020, weights extri. Used for stylised fact 2.
# ==============================================================================

cat("Generating education-by-state graph...\n")

bw_start <- as.Date("2016-01-01")
bw_end   <- as.Date("2020-12-31")

state_levels <- c("W", "WW", "Wage + SE", "SE", "Wage + Micro", "Micro")

educ_levels <- c("High (Licence+)", "Upper-interm (Bac+2)", "Upper-sec (Bac)",
                 "Lower-sec / None")
educ_colors <- c(
  "High (Licence+)"      = "#1F78B4",
  "Upper-interm (Bac+2)" = "#33A02C",
  "Upper-sec (Bac)"      = "#FF7F00",
  "Lower-sec / None"     = "#E31A1C"
)

filtered <- df_arrow |>
  filter(
    acteu %in% ACTEU_FILTER,
    age >= 15, age < 65,
    date >= bw_start, date <= bw_end,
    coalesce(nafg010n, "")     != "AZ",
    coalesce(nafg010pro2n, "") != "AZ"
  ) |>
  mutate(
    educ = factor(case_when(
      dip %in% c("10","12","21","22") ~ educ_levels[1],
      dip %in% c("30","31","32","33") ~ educ_levels[2],
      dip %in% c("41","42","43","44") ~ educ_levels[3],
      dip %in% c("50","60","70","71") ~ educ_levels[4],
      TRUE                            ~ NA_character_
    ), levels = educ_levels)
  ) |>
  filter(!is.na(educ))

# Non-exclusive state membership: Micro is a subset of SE, Wage + Micro is a subset of Wage + SE.
# Obs may appear in multiple states; downstream metrics normalize within state.
base <- bind_rows(
  filtered |>
    filter((!is.na(micro_type) & micro_type == "Wage only") |
           (!is.na(indep_type) & indep_type == "Wage only")) |>
    mutate(state = "W"),
  filtered |>
    filter((!is.na(micro_type) & micro_type == "Wage + Wage") |
           (!is.na(indep_type) & indep_type == "Wage + Wage")) |>
    mutate(state = "WW"),
  filtered |>
    filter(!is.na(indep_type) & indep_type == "Wage + Independent") |>
    mutate(state = "Wage + SE"),
  filtered |>
    filter(!is.na(indep_type) & indep_type == "Independent only") |>
    mutate(state = "SE"),
  filtered |>
    filter(!is.na(micro_type) & micro_type == "Wage + Micro") |>
    mutate(state = "Wage + Micro"),
  filtered |>
    filter(!is.na(micro_type) & micro_type == "Micro only") |>
    mutate(state = "Micro")
) |>
  mutate(state = factor(state, levels = state_levels))

shares <- base |>
  group_by(state, educ) |>
  summarise(w = sum(extri, na.rm = TRUE), .groups = "drop") |>
  group_by(state) |>
  mutate(share = w / sum(w) * 100) |>
  ungroup()

n_state <- base |>
  group_by(state) |>
  summarise(n = n(), .groups = "drop")

cat("   Cell counts (state):\n")
for (i in seq_len(nrow(n_state))) {
  cat(sprintf("     %s: n=%s\n",
              n_state$state[i], format(n_state$n[i], big.mark = ",")))
}

p <- ggplot(shares, aes(x = state, y = share, fill = educ)) +
  geom_col(position = "stack", width = 0.7) +
  geom_text(aes(label = sprintf("%.1f", share)),
            position = position_stack(vjust = 0.5),
            size = 3, color = "white", fontface = "bold") +
  scale_fill_manual(values = educ_colors) +
  labs(
    title    = "Education distribution by occupational state",
    subtitle = "Within-state shares (%); 2016-Q1 to 2020-Q4",
    x        = "Occupational state",
    y        = "Within-state share (%)",
    fill     = "Education",
    caption  = "Weighted by extri. acteu=1, age 15-64, no agriculture (primary or secondary). Education from `dip`. SE/Wage + SE are broad: include Micro/Wage + Micro respectively."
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
out <- file.path(output_dir, "graph_education_by_state.png")
ggsave(out, plot = p, width = 11, height = 7, dpi = 300)
cat(paste0("Saved: ", out, "\n"))
cat("Education-by-state graph completed!\n")
