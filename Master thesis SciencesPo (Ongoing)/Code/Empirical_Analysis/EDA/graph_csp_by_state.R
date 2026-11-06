# ======= Socio-professional category (CSP) by occupational state ==============
# CSP shares (first digit of csp) within each state. Farmers are excluded with
# agriculture. 2016-2020, weights extri.
# ==============================================================================

cat("Generating CSP-by-state graph...\n")

bw_start <- as.Date("2016-01-01")
bw_end   <- as.Date("2020-12-31")

state_levels <- c("W", "WW", "Wage + SE", "SE", "Wage + Micro", "Micro")

csp_codes  <- c("2", "3", "4", "5", "6")
csp_levels <- c("Artisans / CCE", "Cadres",
                "Prof. intermédiaires", "Employés", "Ouvriers")
csp_map    <- setNames(csp_levels, csp_codes)
csp_colors <- c(
  "Artisans / CCE"       = "#A6CEE3",
  "Cadres"               = "#1F78B4",
  "Prof. intermédiaires" = "#33A02C",
  "Employés"             = "#FF7F00",
  "Ouvriers"             = "#E31A1C"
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
    csp_first = case_when(
      !is.na(csp) & as.integer(csp) %/% 10L %in% 2:6 ~
        as.character(as.integer(csp) %/% 10L),
      TRUE ~ NA_character_
    ),
    csp_lab = factor(csp_map[csp_first], levels = csp_levels)
  ) |>
  filter(!is.na(csp_lab))

# Non-exclusive state membership: Micro is a subset of SE, Wage + Micro is a subset of Wage + SE.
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
  group_by(state, csp_lab) |>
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

p <- ggplot(shares, aes(x = state, y = share, fill = csp_lab)) +
  geom_col(position = position_dodge(width = 0.85), width = 0.8) +
  geom_text(aes(label = sprintf("%.0f", share)),
            position = position_dodge(width = 0.85),
            vjust = -0.4, size = 2.7) +
  scale_fill_manual(values = csp_colors) +
  labs(
    title    = "CSP composition within each occupational state",
    subtitle = "Within-state shares (%); CSP of primary job; 2016-Q1 to 2020-Q4",
    x        = "Occupational state",
    y        = "Within-state share (%)",
    fill     = "CSP",
    caption  = "Weighted by extri. acteu=1, age 15-64, no agriculture (primary or secondary). Agriculteurs (CSP 1) excluded by sample filter. SE/Wage + SE are broad: include Micro/Wage + Micro respectively."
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
out <- file.path(output_dir, "graph_csp_by_state.png")
ggsave(out, plot = p, width = 12, height = 7, dpi = 300)
cat(paste0("Saved: ", out, "\n"))
cat("CSP-by-state graph completed!\n")
