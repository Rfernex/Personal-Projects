# === EDA: Active-population composition — quarterly stacked bar charts ========
# Purpose  : (1) Diagnose dip variable coding in the raw data to understand
#                why education ITS shows near-100% "Non renseigné" pre-reform.
#            (2) Plot quarterly weighted share (acteu = 1, age 15–65) for the
#                five composition variables over 2016-Q1 to 2020-Q1, with a
#                vertical line at the 2018-Q1 reform date.
# Variables: educ4 (dip), marital3 (matri), gender_lab (sexe),
#            age4 (age, 15-65 only), children4 (nbenfind)
# Weights  : extri (cross-sectional)
# Output   : output/EDA/graph_comp_barchart_{educ,marital,gender,age,children}.png
# =============================================================================

cat("Starting EDA: composition bar charts...\n")

comp_start  <- as.Date("2016-01-01")
comp_end    <- as.Date("2020-03-31")
reform_date <- as.Date("2018-01-01")

# =============================================================================
# 1. Diagnose dip distribution in the raw data
# =============================================================================

cat("\n--- Diagnostic: raw dip values (acteu = 1, 2016-Q1 to 2020-Q1) ---\n")

dip_check <- df_arrow |>
  filter(acteu %in% ACTEU_FILTER, date >= comp_start, date <= comp_end,
         !is.na(age), age >= 15, age < 65) |>
  mutate(dip_val = as.character(dip)) |>
  group_by(dip_val) |>
  summarise(n_obs = n(), wt = sum(extri, na.rm = TRUE), .groups = "drop") |>
  arrange(desc(n_obs))

cat("  Top dip values (unweighted obs count):\n")
print(as.data.frame(head(dip_check, 20)), row.names = FALSE)
cat(sprintf("  Total distinct dip values: %d\n", nrow(dip_check)))
cat(sprintf("  NA count: %d obs\n",
            sum(is.na(df_arrow$dip[df_arrow$acteu %in% ACTEU_FILTER &
                                     df_arrow$date >= comp_start &
                                     df_arrow$date <= comp_end &
                                     !is.na(df_arrow$age) &
                                     df_arrow$age >= 15 &
                                     df_arrow$age < 65]))))

# Also check ddipl for comparison
cat("\n--- Diagnostic: raw ddipl values (acteu = 1, 2016-Q1 to 2020-Q1) ---\n")

ddipl_check <- df_arrow |>
  filter(acteu %in% ACTEU_FILTER, date >= comp_start, date <= comp_end,
         !is.na(age), age >= 15, age < 65) |>
  mutate(ddipl_val = as.character(ddipl)) |>
  group_by(ddipl_val) |>
  summarise(n_obs = n(), .groups = "drop") |>
  arrange(desc(n_obs))

cat("  ddipl values:\n")
print(as.data.frame(ddipl_check), row.names = FALSE)

cat("\n--------------------------------------------------------------\n")

# =============================================================================
# 2. Recode composition variables
# =============================================================================

df_comp_eda <- df_arrow |>
  filter(acteu %in% ACTEU_FILTER, date >= comp_start, date <= comp_end,
         !is.na(age), age >= 15, age < 65) |>
  mutate(
    quarter_date = date,

    sector5 = factor(case_when(
      nafg010n == "AZ"                          ~ "Agriculture",
      nafg010n %in% c("BE", "FZ")              ~ "Industry & Construction",
      nafg010n == "GI"                          ~ "Trade/transport/hospitality",
      nafg010n %in% c("JZ", "KZ", "LZ", "MN") ~ "Business services & finance",
      nafg010n %in% c("OQ", "RU")              ~ "Public/social/other",
      TRUE ~ NA_character_
    ), levels = c(
      "Agriculture", "Industry & Construction", "Trade/transport/hospitality",
      "Business services & finance", "Public/social/other"
    )),

    # dip is a character variable in the parquet ("10", "12", ... "71", "" = Vide)
    educ4 = factor(case_when(
      dip %in% c("10", "12", "21", "22")    ~ "High (\u2265 licence)",
      dip %in% c("30", "31", "32", "33")    ~ "Upper-interm. (bac+2)",
      dip %in% c("41", "42", "43", "44")    ~ "Upper-sec. (bac)",
      dip %in% c("50", "60", "70", "71")    ~ "Lower-sec. or below",
      TRUE                                   ~ "Non renseign\u00e9"
    ), levels = c("High (\u2265 licence)", "Upper-interm. (bac+2)",
                  "Upper-sec. (bac)", "Lower-sec. or below",
                  "Non renseign\u00e9")),

    marital3 = factor(case_when(
      matri == 1L           ~ "Single",
      matri == 2L           ~ "Married",
      matri %in% c(3L, 4L) ~ "Previously married",
      TRUE ~ NA_character_
    ), levels = c("Single", "Married", "Previously married")),

    gender_lab = factor(case_when(
      sexe == 1L ~ "Male",
      sexe == 2L ~ "Female",
      TRUE ~ NA_character_
    ), levels = c("Male", "Female")),

    age4 = factor(case_when(
      age >= 15 & age < 25  ~ "15-25",
      age >= 25 & age < 35  ~ "25-35",
      age >= 35 & age < 50  ~ "35-50",
      age >= 50 & age <= 65 ~ "50-65",
      TRUE ~ NA_character_
    ), levels = c("15-25", "25-35", "35-50", "50-65")),

    children4 = factor(case_when(
      nbenfind == 0L                    ~ "0",
      nbenfind == 1L                    ~ "1",
      nbenfind == 2L                    ~ "2",
      !is.na(nbenfind) & nbenfind >= 3L ~ "3+",
      TRUE ~ NA_character_
    ), levels = c("0", "1", "2", "3+"))
  )

cat("   Recoded composition variables.\n")

# =============================================================================
# 3. Compute quarterly weighted shares per variable
# =============================================================================

make_shares <- function(df, var) {
  df |>
    filter(!is.na(.data[[var]])) |>
    group_by(quarter_date) |>
    mutate(total_wt = sum(extri, na.rm = TRUE)) |>
    group_by(quarter_date, cat = .data[[var]]) |>
    summarise(
      share = sum(extri, na.rm = TRUE) / first(total_wt) * 100,
      .groups = "drop"
    ) |>
    mutate(cat = factor(cat, levels = levels(df[[var]])))
}

shares_sector  <- make_shares(df_comp_eda, "sector5")
shares_educ    <- make_shares(df_comp_eda, "educ4")
shares_marital <- make_shares(df_comp_eda, "marital3")
shares_gender  <- make_shares(df_comp_eda, "gender_lab")
shares_age     <- make_shares(df_comp_eda, "age4")
shares_children <- make_shares(df_comp_eda, "children4")

cat("   Quarterly shares computed.\n")

# =============================================================================
# 4. Plot helper
# =============================================================================

palette_5 <- c("#377EB8", "#E41A1C", "#4DAF4A", "#FF7F00", "#984EA3")
palette_4 <- c("#377EB8", "#E41A1C", "#4DAF4A", "#FF7F00")
palette_3 <- c("#377EB8", "#E41A1C", "#4DAF4A")
palette_2 <- c("#377EB8", "#E41A1C")

make_bar_chart <- function(shares_df, var_label, palette, slug) {
  p <- ggplot(shares_df, aes(x = quarter_date, y = share, fill = cat)) +
    geom_col(width = 75, position = "stack") +
    geom_vline(xintercept = as.numeric(reform_date),
               linetype = "dotted", color = "black", linewidth = 0.8) +
    annotate("text", x = reform_date, y = 101,
             label = "Reform (2018-Q1)", hjust = -0.05, size = 3,
             fontface = "italic", color = "black") +
    scale_fill_manual(values = palette) +
    scale_x_date(date_breaks = "1 year", date_labels = "%Y",
                 limits = c(comp_start - 30, comp_end + 30)) +
    scale_y_continuous(limits = c(0, 105), expand = c(0, 0)) +
    labs(
      title    = paste0("Composition: ", var_label),
      subtitle = "Share of active population (acteu = 1, age 15\u201365) by quarter",
      x = NULL, y = "Share (%)", fill = NULL,
      caption  = paste0(
        "Weighted shares (extri). Each bar sums to 100% of non-missing observations. ",
        "Window: 2016-Q1 to 2020-Q1."
      )
    ) +
    theme_minimal() +
    theme(
      plot.title       = element_text(face = "bold", size = 13),
      plot.subtitle    = element_text(size = 10),
      plot.caption     = element_text(hjust = 0, size = 7.5),
      axis.text.x      = element_text(angle = 45, hjust = 1),
      legend.position  = "bottom",
      panel.background = element_rect(fill = "white", color = NA),
      plot.background  = element_rect(fill = "white", color = NA)
    )

  out <- file.path(output_dir, paste0("graph_comp_barchart_", slug, ".png"))
  ggsave(out, plot = p, width = 11, height = 5.5, dpi = 300)
  cat(paste0("    Graph: ", basename(out), "\n"))
}

# =============================================================================
# 5. Generate all 5 charts
# =============================================================================

cat("\n=== Generating composition bar charts ===\n")
make_bar_chart(shares_sector,   "Sector of main job",    palette_5, "sector")
make_bar_chart(shares_educ,     "Education level",       palette_5, "educ")
make_bar_chart(shares_marital,  "Marital status",        palette_3, "marital")
make_bar_chart(shares_gender,   "Gender",                palette_2, "gender")
make_bar_chart(shares_age,      "Age group (15\u201365)", palette_4, "age")
make_bar_chart(shares_children, "Children in household", palette_4, "children")

cat("\n========================================\n")
cat("EDA composition bar charts — completed!\n")
cat("  Check graph_comp_barchart_educ.png and console output for dip coding diagnosis.\n")
cat("========================================\n")
