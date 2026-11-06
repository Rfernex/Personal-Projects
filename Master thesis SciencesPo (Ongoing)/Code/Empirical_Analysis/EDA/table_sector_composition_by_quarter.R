
# ======= Sector composition by quarter ========================================
# Share of each entrepreneurial state in traditional sectors (BE, FZ, GI) vs
# service sectors (JZ to RU), by quarter, 2016-2019. Weights extri.
# ==============================================================================

cat("Starting sector composition by quarter table...\n")

source(file.path(script_dir, "utils", "latex_helpers.R"))

win_start <- as.Date("2016-01-01")
win_end   <- as.Date("2019-12-31")

group_a_codes <- c("AZ", "BE", "FZ", "GI")
group_b_codes <- c("JZ", "KZ", "LZ", "MN", "OQ", "RU")

# ======= 1. Population configs =================================================

configs <- list(
  list(label = "Micro only",         type_var = "micro_type", type_val = "Micro only",         sector_var = "nafg010n"),
  list(label = "Wage + Micro",        type_var = "micro_type", type_val = "Wage + Micro",        sector_var = "nafg010pro2n"),
  list(label = "Independent only",    type_var = "indep_type", type_val = "Independent only",    sector_var = "nafg010n"),
  list(label = "Wage + Independent",  type_var = "indep_type", type_val = "Wage + Independent",  sector_var = "nafg010pro2n")
)

# ======= 2. Compute quarterly weighted shares per population ===================

results_list <- lapply(configs, function(cfg) {

  df_pop <- df_arrow |>
    filter(
      acteu %in% ACTEU_FILTER,
      !is.na(age), age >= 15L, age < 65L,
      !is.na(extri),
      date >= win_start, date <= win_end,
      .data[[cfg$type_var]] == cfg$type_val
    )

  n_total <- nrow(df_pop)

  df_sec <- df_pop |>
    filter(!is.na(.data[[cfg$sector_var]])) |>
    mutate(
      sector_raw = .data[[cfg$sector_var]],
      in_group_a = sector_raw %in% group_a_codes,
      in_group_b = sector_raw %in% group_b_codes,
      year_quarter = paste0(year(date), "-Q", quarter(date))
    )

  coverage_pct <- 100 * nrow(df_sec) / n_total
  cat(sprintf("  %-25s n=%s | sector coverage: %.1f%%\n",
              cfg$label,
              format(n_total, big.mark = ","),
              coverage_pct))

  df_sec |>
    group_by(year_quarter) |>
    summarise(
      group_a_pct  = weighted.mean(in_group_a, extri, na.rm = TRUE) * 100,
      group_b_pct  = weighted.mean(in_group_b, extri, na.rm = TRUE) * 100,
      n_unweighted = n(),
      .groups = "drop"
    ) |>
    mutate(population = cfg$label)
})

results_long <- bind_rows(results_list)

# =============================================================================
# 3. Pivot wide: rows = quarters, columns = Group B% x 4 populations
#    (Group A = 100% - Group B after NA exclusion; show both for transparency)
# =============================================================================

results_wide <- results_long |>
  select(year_quarter, population, group_a_pct, group_b_pct) |>
  pivot_wider(
    id_cols     = year_quarter,
    names_from  = population,
    values_from = c(group_a_pct, group_b_pct),
    names_glue  = "{population}|||{.value}"
  ) |>
  arrange(year_quarter)

# Reorder columns: interleave group_a and group_b for each population
pop_labels <- c("Micro only", "Wage + Micro", "Independent only", "Wage + Independent")
interleaved_cols <- unlist(lapply(pop_labels, function(p)
  c(paste0(p, "|||group_a_pct"), paste0(p, "|||group_b_pct"))))
results_wide <- results_wide[, c("year_quarter", interleaved_cols)]

# ======= 4. Console preview (Group B shares only for readability) ==============

cat("\n  Group B share (%) per quarter:\n")
preview <- results_wide |>
  select(year_quarter, ends_with("group_b_pct")) |>
  mutate(across(where(is.numeric), ~ round(.x, 1)))
colnames(preview) <- c("Quarter", "Micro only", "Wage+Micro", "Indep only", "Wage+Indep")
print(as.data.frame(preview))

# ======= 5. LaTeX table (kableExtra) ===========================================

tbl_data <- results_wide |>
  mutate(across(where(is.numeric), ~ round(.x, 1)))

# Build display-ready column vector (Quarter + 8 numeric cols)
colnames(tbl_data) <- c(
  "Quarter",
  rep(c("Grp A", "Grp B"), 4)
)

# Spanning header: each population spans 2 columns
header_above <- c(" " = 1,
                  "Micro only"        = 2,
                  "Wage + Micro"       = 2,
                  "Independent only"   = 2,
                  "Wage + Independent" = 2)

ktbl <- kbl(
  tbl_data,
  format    = "latex",
  booktabs  = TRUE,
  linesep   = "",
  digits    = 1,
  align     = c("l", rep("r", 8)),
  caption   = paste0(
    "Sector composition by quarter for the four ITS GEE logit samples (2016-Q1 to 2019-Q4). ",
    "\\textit{Grp A} = Agriculture + Industry \\& Construction + Trade/transport/hospitality; ",
    "\\textit{Grp B} = Business services \\& finance + Public/social/other. ",
    "Shares are survey-weighted (extri), computed conditional on non-missing sector code. ",
    "Primary owners: sector from \\texttt{nafg010n}; ",
    "secondary owners: sector from \\texttt{nafg010pro2n}. ",
    "Sample: acteu = 1, age $\\geq$ 15."
  ),
  label = "tab:sector_composition_by_quarter"
) |>
  add_header_above(header_above) |>
  kable_styling(
    latex_options = c("hold_position", "scale_down"),
    font_size     = 9
  ) |>
  row_spec(8, hline_after = TRUE)   # visual break between pre- and post-reform

out_tex <- file.path(output_dir, "table_sector_composition_by_quarter.tex")
cat(as.character(ktbl), file = out_tex)
cat(paste0("  Table: ", basename(out_tex), "\n"))

write_standalone_tex(
  as.character(ktbl),
  sub("\\.tex$", "_standalone.tex", out_tex)
)
compile_pdf("sector_composition_by_quarter", output_dir, file_prefix = "table")

cat("\n========================================\n")
cat("Sector composition by quarter table completed!\n")
cat(paste0("  Output: table_sector_composition_by_quarter.tex\n"))
cat("========================================\n")
