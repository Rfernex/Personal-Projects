# === ITS: Active-population composition checks + EDA bar charts ===============
# Purpose  : Detect potential discontinuities at the 2018-Q1 reform date in the
#            demographic composition of the active population.
#            A significant β2 or β3 would signal that observed WSE shifts could
#            partly reflect composition changes rather than a pure behavioural
#            response.
# Variables: sector5 (nafg010n), educ4 (dip), marital3 (matri),
#            gender (sexe), age4 (age, 15-65), children4 (nbenfind)
# Model    : share_kt = α + β1·t + β2·post_t + β3·P_t + quarter FE + ε
# Estimator: Prais-Winsten GLS with AR(1) correction
# Window   : 2016-Q1 to 2020-Q1
# Filter   : acteu %in% ACTEU_FILTER, age >= 15, age < 65
# Weights  : extri (cross-sectional)
# Also     : EDA stacked bar charts for educ and sector → EDA/
# Note     : build_panel, fit_its_pw, write_its_table, write_standalone_tex,
#            fmt_cell, row_labels_its, reform_date are available from the session
#            (defined in ITS_extensive_margin_response.R, sourced earlier).
# =============================================================================

cat("Starting ITS: active-population composition checks...\n")

source(file.path(script_dir, "utils", "latex_helpers.R"))

# =============================================================================
# 0. Window config
# =============================================================================

comp_start   <- as.Date("2016-01-01")
comp_end     <- as.Date("2020-03-31")   # inclusive of 2020-Q1
window_label <- "2016-Q1 to 2020-Q1"

# =============================================================================
# 1. Recode structural variables onto a working data frame
# =============================================================================

df_comp <- df_arrow |>
  mutate(

    # ── Sector of main job (nafg010n → 5 broad groups) ───────────────────────
    sector5 = factor(case_when(
      nafg010n == "AZ"                          ~ "Agriculture",
      nafg010n %in% c("BE", "FZ")              ~ "Industry \u0026 Construction",
      nafg010n == "GI"                          ~ "Trade/transport/hospitality",
      nafg010n %in% c("JZ", "KZ", "LZ", "MN") ~ "Business services \u0026 finance",
      nafg010n %in% c("OQ", "RU")              ~ "Public/social/other",
      TRUE ~ NA_character_
    ), levels = c(
      "Agriculture", "Industry \u0026 Construction", "Trade/transport/hospitality",
      "Business services \u0026 finance", "Public/social/other"
    )),

    # ── Education level (dip → 4 ordered groups + non renseigné) ─────────────
    # dip = diplôme le plus élevé obtenu (2-digit INSEE EEC code).
    # Catch-all keeps "non renseigné" so no active workers are dropped.
    # dip is a character variable in the parquet ("10", "12", ... "71", "" = Vide)
    educ4 = factor(case_when(
      dip %in% c("10", "12", "21", "22")      ~ "High (\u2265 licence)",
      dip %in% c("30", "31", "32", "33")      ~ "Upper-intermediate (bac+2)",
      dip %in% c("41", "42", "43", "44")      ~ "Upper-secondary (bac)",
      dip %in% c("50", "60", "70", "71")      ~ "Lower-secondary or below",
      TRUE                                     ~ "Non renseign\u00e9"
    ), levels = c(
      "High (\u2265 licence)", "Upper-intermediate (bac+2)",
      "Upper-secondary (bac)", "Lower-secondary or below", "Non renseign\u00e9"
    )),

    # ── Marital status (matri → 3 groups) ────────────────────────────────────
    marital3 = factor(case_when(
      matri == 1L             ~ "Single",
      matri == 2L             ~ "Married",
      matri %in% c(3L, 4L)   ~ "Previously married",
      TRUE ~ NA_character_
    ), levels = c("Single", "Married", "Previously married")),

    # ── Gender (sexe → labelled factor) ──────────────────────────────────────
    gender_lab = factor(case_when(
      sexe == 1L ~ "Male",
      sexe == 2L ~ "Female",
      TRUE ~ NA_character_
    ), levels = c("Male", "Female")),

    # ── Age groups (15–65; outside range → NA → dropped by build_panel) ──────
    age4 = factor(case_when(
      age >= 15 & age < 25  ~ "15-25",
      age >= 25 & age < 35  ~ "25-35",
      age >= 35 & age < 50  ~ "35-50",
      age >= 50 & age <= 65 ~ "50-65",
      TRUE ~ NA_character_
    ), levels = c("15-25", "25-35", "35-50", "50-65")),

    # ── Children in household (nbenfind → 0 / 1 / 2 / 3+) ───────────────────
    children4 = factor(case_when(
      nbenfind == 0L                      ~ "0",
      nbenfind == 1L                      ~ "1",
      nbenfind == 2L                      ~ "2",
      !is.na(nbenfind) & nbenfind >= 3L   ~ "3+",
      TRUE ~ NA_character_
    ), levels = c("0", "1", "2", "3+"))

  )

cat("   Recoded: sector5, educ4, marital3, gender_lab, age4, children4\n")

# Sector diagnostic: nafg010n → sector5 mapping and counts
cat("\n   nafg010n distribution (acteu=1, 2016-2020):\n")
tbl_sector_diag <- df_comp |>
  filter(acteu %in% ACTEU_FILTER, date >= comp_start, date <= comp_end, !is.na(age), age >= 15, age < 65) |>
  group_by(nafg010n, sector5) |>
  summarise(n = n(), .groups = "drop") |>
  arrange(desc(n))
print(as.data.frame(tbl_sector_diag), row.names = FALSE)

# Education diagnostic: dip distribution
cat("\n   dip distribution (active pop, 2016-2020):\n")
df_educ_diag <- df_comp |>
  filter(acteu %in% ACTEU_FILTER, date >= comp_start, date <= comp_end, !is.na(age), age >= 15, age < 65)
print(sort(table(df_educ_diag$educ4, useNA = "ifany"), decreasing = TRUE))

# =============================================================================
# 2. Variable registry
# =============================================================================

comp_vars <- list(
  list(
    type_col = "sector5",
    cats     = c("Agriculture", "Industry \u0026 Construction",
                 "Trade/transport/hospitality",
                 "Business services \u0026 finance",
                 "Public/social/other"),
    label    = "Sector of main job",
    slug     = "sector"
  ),
  list(
    type_col = "educ4",
    cats     = c("High (\u2265 licence)", "Upper-intermediate (bac+2)",
                 "Upper-secondary (bac)", "Lower-secondary or below",
                 "Non renseign\u00e9"),
    label    = "Education level",
    slug     = "educ"
  ),
  list(
    type_col = "marital3",
    cats     = c("Single", "Married", "Previously married"),
    label    = "Marital status",
    slug     = "marital"
  ),
  list(
    type_col = "gender_lab",
    cats     = c("Male", "Female"),
    label    = "Gender",
    slug     = "gender"
  ),
  list(
    type_col = "age4",
    cats     = c("15-25", "25-35", "35-50", "50-65"),
    label    = "Age group",
    slug     = "age"
  ),
  list(
    type_col = "children4",
    cats     = c("0", "1", "2", "3+"),
    label    = "Children in household",
    slug     = "children"
  )
)

# =============================================================================
# 3. Faceted plot helper
# =============================================================================

make_comp_plot <- function(results, cats, var_label, ref_date, window_label) {
  plot_df <- bind_rows(lapply(results, `[[`, "data")) |>
    mutate(indep_cat = factor(indep_cat, levels = cats))

  n_col <- if (length(cats) <= 3) length(cats) else 2L

  ggplot(plot_df, aes(x = date)) +
    geom_point(aes(y = share), size = 1.1, alpha = 0.45, color = "grey40") +
    geom_line(aes(y = trend_pre),  color = "#377EB8", linewidth = 1.0, na.rm = TRUE) +
    geom_line(aes(y = trend_post), color = "#E41A1C", linewidth = 1.0, na.rm = TRUE) +
    geom_line(aes(y = cf_post),    color = "#377EB8", linetype = "dashed",
              linewidth = 0.75, alpha = 0.65, na.rm = TRUE) +
    geom_vline(xintercept = ref_date, linetype = "dotted",
               color = "black", linewidth = 0.8) +
    annotate("text", x = ref_date, y = Inf, label = "Reform",
             hjust = -0.1, vjust = 1.5, size = 2.6, fontface = "italic") +
    facet_wrap(~ indep_cat, scales = "free_y", ncol = n_col) +
    scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
    labs(
      title    = paste0("ITS composition check: ", var_label),
      subtitle = "Share of active population (acteu = 1, age \u2265 15) in each category",
      x = "Year", y = "Share (%)",
      caption  = paste0(
        "Points: observed quarterly weighted shares (extri). ",
        "Blue solid: ITS model trend (pre/post). Blue dashed: counterfactual.\n",
        "Estimator: Prais-Winsten GLS with quarter FE. ",
        "Window: ", window_label, "."
      )
    ) +
    theme_minimal() +
    theme(
      plot.title       = element_text(face = "bold", size = 13),
      plot.subtitle    = element_text(size = 10),
      plot.caption     = element_text(hjust = 0, size = 7),
      strip.text       = element_text(face = "bold", size = 9),
      axis.text.x      = element_text(angle = 45, hjust = 1, size = 7),
      panel.background = element_rect(fill = "white", color = NA),
      plot.background  = element_rect(fill = "white", color = NA)
    )
}

# =============================================================================
# 4. Main loop — ITS for all composition variables
# =============================================================================

cat(paste0("\n=== ITS composition checks (", window_label, ") ===\n"))

for (v in comp_vars) {
  type_col <- v$type_col
  cats     <- v$cats
  v_label  <- v$label
  slug     <- v$slug
  cat(paste0("  [", type_col, "]\n"))

  panel   <- build_panel(df_comp, type_col, cats, comp_start, comp_end, reform_date)
  results <- setNames(lapply(cats, function(cn) fit_its_pw(panel, cn, reform_date)), cats)

  n_rows <- ceiling(length(cats) / 2L)
  p      <- make_comp_plot(results, cats, v_label, reform_date, window_label)
  out_g  <- file.path(output_dir, paste0("graph_comp_", slug, ".png"))
  ggsave(out_g, plot = p, width = 12, height = 4 * n_rows, dpi = 300)
  cat(paste0("    Graph:  ", basename(out_g), "\n"))

  write_its_table(results, cats, type_col, v_label, slug, window_label, output_dir,
                  file_prefix = "comp")
  compile_pdf(slug, output_dir, "table_comp")
}

# =============================================================================
# 5. EDA stacked bar charts — education & sector
# =============================================================================

cat("\n=== EDA bar charts (education & sector) ===\n")
output_dir_eda <- file.path(base_output_dir, "EDA")
if (!dir.exists(output_dir_eda)) dir.create(output_dir_eda, recursive = TRUE)

# ── Education EDA ────────────────────────────────────────────────────────────
cat("[1/2] Education EDA bar chart...\n")

# Shorter labels for bar chart legibility
cats_educ_eda <- c("High (\u2265 licence)", "Upper-interm. (bac+2)",
                   "Upper-sec. (bac)", "Lower-sec. or below", "Non renseign\u00e9")

shares_educ <- df_arrow |>
  filter(acteu %in% ACTEU_FILTER, date >= comp_start, date <= comp_end,
         !is.na(age), age >= 15, age < 65) |>
  mutate(educ4_eda = factor(case_when(
    dip %in% c("10", "12", "21", "22") ~ "High (\u2265 licence)",
    dip %in% c("30", "31", "32", "33") ~ "Upper-interm. (bac+2)",
    dip %in% c("41", "42", "43", "44") ~ "Upper-sec. (bac)",
    dip %in% c("50", "60", "70", "71") ~ "Lower-sec. or below",
    TRUE                               ~ "Non renseign\u00e9"
  ), levels = cats_educ_eda)) |>
  filter(!is.na(educ4_eda)) |>
  group_by(date) |> mutate(total_wt = sum(extri, na.rm = TRUE)) |>
  group_by(date, cat = educ4_eda) |>
  summarise(share = sum(extri, na.rm = TRUE) / first(total_wt) * 100, .groups = "drop") |>
  mutate(cat = factor(cat, levels = cats_educ_eda))

p_educ_eda <- ggplot(shares_educ, aes(x = date, y = share, fill = cat)) +
  geom_col(width = 75, position = "stack") +
  geom_vline(xintercept = as.numeric(reform_date),
             linetype = "dotted", color = "black", linewidth = 0.8) +
  annotate("text", x = reform_date, y = 101, label = "Reform (2018-Q1)",
           hjust = -0.05, size = 3, fontface = "italic") +
  scale_fill_manual(values = c("#377EB8", "#E41A1C", "#4DAF4A", "#FF7F00", "#984EA3")) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y",
               limits = c(comp_start - 30, comp_end + 30)) +
  scale_y_continuous(limits = c(0, 105), expand = c(0, 0)) +
  labs(title    = "Composition: Education level",
       subtitle = "Share of active population (acteu = 1, age \u2265 15) by quarter",
       x = NULL, y = "Share (%)", fill = NULL,
       caption  = paste0("Weighted shares (extri). Each bar sums to 100% of non-missing obs. ",
                         "Window: ", window_label, ".")) +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 13),
        plot.subtitle = element_text(size = 10),
        plot.caption = element_text(hjust = 0, size = 7.5),
        axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "bottom",
        panel.background = element_rect(fill = "white", color = NA),
        plot.background  = element_rect(fill = "white", color = NA))

out_educ_eda <- file.path(output_dir_eda, "graph_comp_barchart_educ.png")
ggsave(out_educ_eda, plot = p_educ_eda, width = 11, height = 5.5, dpi = 300)
cat(paste0("   EDA graph: ", basename(out_educ_eda), "\n"))

# ── Sector EDA ───────────────────────────────────────────────────────────────
cat("[2/2] Sector EDA bar chart...\n")

cats_sector_eda <- c("Agriculture", "Industry \u0026 Construction",
                     "Trade/transport/hospitality",
                     "Business services \u0026 finance",
                     "Public/social/other")

shares_sector <- df_comp |>
  filter(acteu %in% ACTEU_FILTER, date >= comp_start, date <= comp_end,
         !is.na(age), age >= 15, age < 65, !is.na(sector5)) |>
  group_by(date) |> mutate(total_wt = sum(extri, na.rm = TRUE)) |>
  group_by(date, cat = sector5) |>
  summarise(share = sum(extri, na.rm = TRUE) / first(total_wt) * 100, .groups = "drop") |>
  mutate(cat = factor(cat, levels = cats_sector_eda))

p_sector_eda <- ggplot(shares_sector, aes(x = date, y = share, fill = cat)) +
  geom_col(width = 75, position = "stack") +
  geom_vline(xintercept = as.numeric(reform_date),
             linetype = "dotted", color = "black", linewidth = 0.8) +
  annotate("text", x = reform_date, y = 101, label = "Reform (2018-Q1)",
           hjust = -0.05, size = 3, fontface = "italic") +
  scale_fill_manual(values = c("#4DAF4A", "#377EB8", "#FF7F00", "#E41A1C", "#984EA3")) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y",
               limits = c(comp_start - 30, comp_end + 30)) +
  scale_y_continuous(limits = c(0, 105), expand = c(0, 0)) +
  labs(title    = "Composition: Sector of main job",
       subtitle = "Share of employed workers (acteu = 1, age \u2265 15) by quarter",
       x = NULL, y = "Share (%)", fill = NULL,
       caption  = paste0("Weighted shares (extri). Each bar sums to 100% of workers with ",
                         "classified sector (nafg010n). Window: ", window_label, ".")) +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 13),
        plot.subtitle = element_text(size = 10),
        plot.caption = element_text(hjust = 0, size = 7.5),
        axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "bottom",
        panel.background = element_rect(fill = "white", color = NA),
        plot.background  = element_rect(fill = "white", color = NA))

out_sector_eda <- file.path(output_dir_eda, "graph_comp_barchart_sector.png")
ggsave(out_sector_eda, plot = p_sector_eda, width = 11, height = 5.5, dpi = 300)
cat(paste0("   EDA graph: ", basename(out_sector_eda), "\n"))

cat("\n========================================\n")
cat("ITS composition checks \u2014 completed!\n")
cat("  ITS graphs : graph_comp_{sector,educ,marital,gender,age,children}.png\n")
cat("  ITS tables : table_comp_{sector,educ,marital,gender,age,children}.pdf\n")
cat("  EDA graphs : EDA/graph_comp_barchart_{educ,sector}.png\n")
cat("========================================\n")
