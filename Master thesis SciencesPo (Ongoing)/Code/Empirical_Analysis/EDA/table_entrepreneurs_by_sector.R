

# === Table: Entrepreneurs by Sector and Time (2013 Q1 - 2020 Q4) ===
# Table showing the number of entrepreneurs by type and sector over time
# ===================================================================

# Calculate weighted counts by quarter, sector, and indep_type
results_table <- df_arrow |>
  filter(
    date >= as.Date("2013-01-01"),
    date <= as.Date("2020-12-31"),
    !is.na(nafg010n),
    !is.na(indep_type),
    acteu %in% ACTEU_FILTER,  # Only active population
    !is.na(age), age >= 15, age < 65
  ) |>
  group_by(date, nafg010n, indep_type) |>
  summarise(count = sum(extri, na.rm = TRUE), .groups = "drop") |>
  collect()

# Sort sectors by share of workers with independent secondary (Wage + Independent)
sector_order <- results_table |>
  filter(indep_type %in% c("Wage + Independent", "Independent + Wage")) |>
  group_by(nafg010n) |>
  summarise(total_hybrid = sum(count), .groups = "drop") |>
  arrange(desc(total_hybrid))

# Create wide format table with sectors as rows and dates/types as columns
table_wide <- results_table |>
  mutate(
    year_quarter = paste0(format(date, "%Y"), "-Q", quarter(date)),
    nafg010n = factor(nafg010n, levels = sector_order$nafg010n)
  ) |>
  arrange(nafg010n, date, indep_type) |>
  pivot_wider(
    names_from = c(year_quarter, indep_type),
    values_from = count,
    values_fill = 0
  )


# Export to LaTeX format
xt_wide <- xtable(table_wide,
                  caption = "Employment Types by Sector and Time (2013 Q1 - 2020 Q4)",
                  label = "tab:employment_types_by_sector")
print(xt_wide,
      file = file.path(output_dir, "table_entrepreneurs_by_sector.tex"),
      include.rownames = FALSE,
      booktabs = TRUE,
      caption.placement = "top",
      size = "\\small",
      scalebox = 0.8)

# Create summary table: sectors as columns, entrepreneur categories as rows
# Show column shares (% within each sector)
summary_table <- results_table |>
  group_by(nafg010n, indep_type) |>
  summarise(total = sum(count), .groups = "drop") |>
  group_by(nafg010n) |>
  mutate(share = total / sum(total) * 100) |>
  ungroup() |>
  select(nafg010n, indep_type, share) |>
  pivot_wider(
    names_from = nafg010n,
    values_from = share,
    values_fill = 0
  ) |>
  mutate(indep_type = factor(indep_type,
    levels = c("Wage only", "Independent only", "Wage + Wage",
               "Wage + Independent", "Independent + Wage", "Independent + Independent"))) |>
  arrange(indep_type)

# Export summary to LaTeX format
xt_summary <- xtable(summary_table,
                     caption = "Summary: Employment Types by Sector (2013-2020)",
                     label = "tab:employment_types_by_sector_summary")
print(xt_summary,
      file = file.path(output_dir, "table_entrepreneurs_by_sector_summary.tex"),
      include.rownames = FALSE,
      booktabs = TRUE,
      caption.placement = "top")

cat("Tables saved successfully!\n")
cat(paste("Number of entrepreneur categories:", nrow(summary_table), "\n"))
cat(paste("Number of sectors (columns):", ncol(summary_table) - 1, "\n"))
cat("\nSummary table structure: Entrepreneur categories (rows) × Sectors (columns)\n")
cat("Values represent % share within each sector (column sums to 100%)\n")
print(summary_table)
