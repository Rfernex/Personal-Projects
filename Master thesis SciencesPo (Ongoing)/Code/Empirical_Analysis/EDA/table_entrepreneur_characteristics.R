# === Table: Characteristics of Entrepreneurs (2013-2020) ===
# Single combined table showing demographic and socio-economic characteristics for each entrepreneur type
# ===========================================================

cat("Analyzing entrepreneur characteristics...\n")

# Use indep_type from main script (already created in df_arrow).
# Education: use dip (patched for 2016-2017 via QC supplementary files in main.R),
# mapped to educ4 with the same grouping as the GEE logit production scripts.
# ddipl is avoided because it has a coding discontinuity between the pre-2018
# and post-2018 EEC methodology that produces a spurious 0%->23% tertiary jump.
characteristics_data <- df_arrow |>
  filter(
    acteu %in% ACTEU_FILTER,
    !is.na(age), age >= 15, age < 65,
    date >= as.Date("2013-01-01"),
    date <= as.Date("2020-12-31"),
    !is.na(indep_type)
  ) |>
  mutate(
    year_quarter = paste0(format(date, "%Y"), "-Q", quarter(date)),
    category     = indep_type,
    educ4 = factor(case_when(
      dip %in% c("10", "12", "21", "22") ~ "High (\u2265 licence)",
      dip %in% c("30", "31", "32", "33") ~ "Upper-intermediate (bac+2)",
      dip %in% c("41", "42", "43", "44") ~ "Upper-secondary (bac)",
      dip %in% c("50", "60", "70", "71") ~ "Lower-secondary or below",
      TRUE                                ~ "Non renseign\u00e9"
    ), levels = c(
      "High (\u2265 licence)", "Upper-intermediate (bac+2)",
      "Upper-secondary (bac)", "Lower-secondary or below", "Non renseign\u00e9"
    ))
  ) |>
  select(date, year_quarter, category, educ4, paiperc, cser, age3, extri) |>
  collect()

cat("Data collected. Creating summary tables...\n")

# ===== TABLE 1: Average characteristics over 2013-2020 (single combined table) =====

# Function to calculate weighted shares for a variable
calculate_weighted_shares <- function(data, var_name, characteristic_label) {
  data |>
    filter(!is.na(!!sym(var_name))) |>
    group_by(category, !!sym(var_name)) |>
    summarise(count = sum(extri, na.rm = TRUE), .groups = "drop") |>
    group_by(category) |>
    mutate(
      total = sum(count),
      share = count / total * 100
    ) |>
    select(category, !!sym(var_name), share) |>
    pivot_wider(
      names_from = category,
      values_from = share,
      values_fill = 0
    ) |>
    mutate(
      Characteristic = characteristic_label,
      Value = as.character(!!sym(var_name))
    ) |>
    select(-!!sym(var_name))
}

# Calculate shares for each characteristic
cat("Calculating shares by education (dip -> educ4)...\n")
shares_educ <- calculate_weighted_shares(characteristics_data, "educ4", "Education")

cat("Calculating shares by father's origin (paiperc)...\n")
shares_paiperc <- calculate_weighted_shares(characteristics_data, "paiperc", "Father's Origin")

cat("Calculating shares by socio-professional category (cser)...\n")
shares_cser <- calculate_weighted_shares(characteristics_data, "cser", "Socio-Professional")

cat("Calculating shares by age category (age3)...\n")
shares_age3 <- calculate_weighted_shares(characteristics_data, "age3", "Age") |>
  mutate(
    Value = case_when(
      Value == "15" ~ "15-29",
      Value == "30" ~ "30-39",
      Value == "40" ~ "40-49",
      Value == "50" ~ "50-59",
      Value == "60" ~ "60+",
      TRUE ~ Value
    )
  )

# Combine all characteristics into a single table
combined_avg <- bind_rows(shares_educ, shares_paiperc, shares_cser, shares_age3) |>
  select(Characteristic, Value, everything())


# Export combined average table to LaTeX
xt_combined <- xtable(combined_avg,
                      caption = "Characteristics of Entrepreneurs by Type (2013-2020 Average)",
                      label = "tab:entrepreneur_characteristics_avg")
print(xt_combined,
      file = file.path(output_dir, "table_entrepreneur_characteristics_avg.tex"),
      include.rownames = FALSE,
      booktabs = TRUE,
      caption.placement = "top",
      size = "\\small")

cat("\nAverage characteristics table saved successfully!\n")
cat("Preview:\n")
print(combined_avg)

# ===== TABLE 2: Evolution by trimester 2013-2020 (single combined table) =====

cat("\n\nCalculating evolution by trimester...\n")

# Function to calculate weighted shares over time
calculate_weighted_shares_time <- function(data, var_name, characteristic_label) {
  data |>
    filter(!is.na(!!sym(var_name))) |>
    group_by(year_quarter, category, !!sym(var_name)) |>
    summarise(count = sum(extri, na.rm = TRUE), .groups = "drop") |>
    group_by(year_quarter, category) |>
    mutate(
      total = sum(count),
      share = count / total * 100
    ) |>
    ungroup() |>
    mutate(
      Characteristic = characteristic_label,
      Value = as.character(!!sym(var_name))
    ) |>
    select(year_quarter, category, Characteristic, Value, share)
}

# Calculate evolution for each characteristic
cat("Calculating education evolution...\n")
evolution_educ <- calculate_weighted_shares_time(characteristics_data, "educ4", "Education")

cat("Calculating father's origin evolution...\n")
evolution_paiperc <- calculate_weighted_shares_time(characteristics_data, "paiperc", "Father's Origin")

cat("Calculating socio-professional category evolution...\n")
evolution_cser <- calculate_weighted_shares_time(characteristics_data, "cser", "Socio-Professional")

cat("Calculating age category evolution...\n")
evolution_age3 <- calculate_weighted_shares_time(characteristics_data, "age3", "Age") |>
  mutate(
    Value = case_when(
      Value == "15" ~ "15-29",
      Value == "30" ~ "30-39",
      Value == "40" ~ "40-49",
      Value == "50" ~ "50-59",
      Value == "60" ~ "60+",
      TRUE ~ Value
    )
  )

# Combine all evolution data
combined_evolution <- bind_rows(evolution_educ, evolution_paiperc, evolution_cser, evolution_age3)

# Transpose to wide format: rows = category + characteristic + value, columns = quarters
combined_evolution_wide <- combined_evolution |>
  unite("Row", category, Characteristic, Value, sep = " - ") |>
  pivot_wider(
    names_from = year_quarter,
    values_from = share,
    values_fill = 0
  ) |>
  arrange(Row)

# Export combined evolution table to LaTeX
xt_evol <- xtable(combined_evolution_wide,
                  caption = "Characteristics of Entrepreneurs by Type - Evolution by Quarter (2013-2020)",
                  label = "tab:entrepreneur_characteristics_evolution")
print(xt_evol,
      file = file.path(output_dir, "table_entrepreneur_characteristics_evolution.tex"),
      include.rownames = FALSE,
      booktabs = TRUE,
      caption.placement = "top",
      size = "\\tiny",
      scalebox = 0.6)

cat("\nEvolution table saved successfully!\n")
cat("\nAll tables saved in:", output_dir, "\n")
cat("\nSummary:\n")
cat("- Combined average table: table_entrepreneur_characteristics_avg.tex\n")
cat("- Combined evolution table: table_entrepreneur_characteristics_evolution.tex\n")
cat("\nCharacteristics analyzed:\n")
cat("  1. Education (educ4 derived from patched dip)\n")
cat("  2. Father's origin (paiperc)\n")
cat("  3. Socio-professional category (cser)\n")
cat("  4. Age category (age3)\n")
