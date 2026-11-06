
# === Table: Gross vs Net Declaration Rates for salmee and salsee ==============
# typsal (for salmee — primary wage income): 1=net, 2=gross, NA=not applicable
# typsec (for salsee — secondary SE income): 1=net, 2=gross, NA=not applicable
#
# Reports count and % share of net/gross/NA declarations broken down by:
#   - Job state (micro_type for salmee/salsee; indep_type for salsee)
#   - Year
#
# Scope  : acteu %in% ACTEU_FILTER, age>=15, all available years (2014-Q2 to 2019-Q4)
# Weight : unweighted counts + weighted shares (extri)
# Note   : df_arrow, script_dir, output_dir provided by main_parquet_parallel.R
# =============================================================================

cat("Starting: gross vs net reporting rates for salmee and salsee...\n")

source(file.path(script_dir, "utils", "latex_helpers.R"))

base_filter <- df_arrow |>
  filter(acteu %in% ACTEU_FILTER, !is.na(age), age >= 15L, age < 65L, !is.na(extri),
         date <= as.Date("2019-12-31"))

# =============================================================================
# 1. salmee — typsal breakdown by micro_type and year
# =============================================================================

cat("  [1/2] salmee (typsal) reporting...\n")

salmee_stats <- base_filter |>
  filter(!is.na(salmee), salmee > 0, salmee < 9999998) |>
  mutate(
    declaration = case_when(
      typsal == 1L ~ "Net",
      typsal == 2L ~ "Gross",
      TRUE         ~ "NA/Other"
    ),
    year_chr = as.character(annee)
  ) |>
  group_by(micro_type, year_chr, declaration) |>
  summarise(
    n_unweighted = n(),
    n_weighted   = sum(extri, na.rm = TRUE),
    .groups = "drop"
  )

# Total per micro_type × year (for % calculation)
salmee_totals <- salmee_stats |>
  group_by(micro_type, year_chr) |>
  summarise(total_unw = sum(n_unweighted),
            total_wgt = sum(n_weighted), .groups = "drop")

salmee_pct <- salmee_stats |>
  left_join(salmee_totals, by = c("micro_type", "year_chr")) |>
  mutate(
    pct_unweighted = 100 * n_unweighted / total_unw,
    pct_weighted   = 100 * n_weighted   / total_wgt
  ) |>
  arrange(micro_type, year_chr, declaration)

cat("\n  salmee — % Net declarations by micro_type and year:\n")
salmee_net <- salmee_pct |>
  filter(declaration == "Net") |>
  select(micro_type, year_chr, n_unweighted, pct_unweighted, pct_weighted) |>
  mutate(across(c(pct_unweighted, pct_weighted), ~ round(.x, 1)))
print(as.data.frame(salmee_net), row.names = FALSE)

# =============================================================================
# 2. salsee — typsec breakdown by micro_type, indep_type and year
# =============================================================================

cat("\n  [2/2] salsee (typsec) reporting...\n")

salsee_stats <- base_filter |>
  filter(!is.na(salsee), salsee > 0, salsee < 9999998) |>
  mutate(
    declaration = case_when(
      typsec == 1L ~ "Net",
      typsec == 2L ~ "Gross",
      TRUE         ~ "NA/Other"
    ),
    year_chr = as.character(annee)
  ) |>
  group_by(micro_type, indep_type, year_chr, declaration) |>
  summarise(
    n_unweighted = n(),
    n_weighted   = sum(extri, na.rm = TRUE),
    .groups = "drop"
  )

salsee_totals <- salsee_stats |>
  group_by(micro_type, indep_type, year_chr) |>
  summarise(total_unw = sum(n_unweighted),
            total_wgt = sum(n_weighted), .groups = "drop")

salsee_pct <- salsee_stats |>
  left_join(salsee_totals, by = c("micro_type", "indep_type", "year_chr")) |>
  mutate(
    pct_unweighted = 100 * n_unweighted / total_unw,
    pct_weighted   = 100 * n_weighted   / total_wgt
  ) |>
  arrange(micro_type, indep_type, year_chr, declaration)

cat("\n  salsee — % Net declarations for pluriactive SE workers by year:\n")
salsee_net <- salsee_pct |>
  filter(
    declaration == "Net",
    (micro_type %in% c("Wage + Micro") | indep_type %in% c("Wage + Independent"))
  ) |>
  mutate(
    job_state = coalesce(
      if_else(!is.na(micro_type) & micro_type == "Wage + Micro", "Wage + Micro", NA_character_),
      if_else(!is.na(indep_type) & indep_type == "Wage + Independent", "Wage + Independent", NA_character_)
    )
  ) |>
  filter(!is.na(job_state)) |>
  select(job_state, year_chr, n_unweighted, pct_unweighted, pct_weighted) |>
  mutate(across(c(pct_unweighted, pct_weighted), ~ round(.x, 1)))
print(as.data.frame(salsee_net), row.names = FALSE)

# =============================================================================
# 3. Summary table: overall % net across all years, by declaration type
# =============================================================================

cat("\n  Overall reporting summary:\n")

salmee_overall <- base_filter |>
  filter(!is.na(salmee), salmee > 0, salmee < 9999998) |>
  mutate(decl = case_when(typsal == 1L ~ "Net", typsal == 2L ~ "Gross", TRUE ~ "NA/Other")) |>
  count(decl) |>
  mutate(pct = round(100 * n / sum(n), 1)) |>
  mutate(variable = "salmee") |>
  rename(declaration = decl, count = n)

salsee_overall <- base_filter |>
  filter(!is.na(salsee), salsee > 0, salsee < 9999998) |>
  mutate(decl = case_when(typsec == 1L ~ "Net", typsec == 2L ~ "Gross", TRUE ~ "NA/Other")) |>
  count(decl) |>
  mutate(pct = round(100 * n / sum(n), 1)) |>
  mutate(variable = "salsee") |>
  rename(declaration = decl, count = n)

overall <- bind_rows(salmee_overall, salsee_overall) |>
  select(variable, declaration, count, pct)

cat("\n")
print(as.data.frame(overall), row.names = FALSE)

# =============================================================================
# 4. LaTeX table (overall summary only — the by-year tables are too wide)
# =============================================================================

tbl_wide <- overall |>
  pivot_wider(names_from = declaration, values_from = c(count, pct),
              names_glue = "{declaration}_{.value}",
              values_fill = list(count = 0L, pct = 0)) |>
  select(variable, any_of(c(
    "Net_count", "Net_pct",
    "Gross_count", "Gross_pct",
    "NA/Other_count", "NA/Other_pct"
  )))

# Dynamic column renaming
col_map <- c(
  variable       = "Variable",
  Net_count      = "Net (n)",    Net_pct      = "Net (%)",
  Gross_count    = "Gross (n)",  Gross_pct    = "Gross (%)",
  `NA/Other_count` = "NA/Other (n)", `NA/Other_pct` = "NA/Other (%)"
)
colnames(tbl_wide) <- col_map[colnames(tbl_wide)]

ktbl <- kbl(
  tbl_wide,
  format   = "latex",
  booktabs = TRUE,
  digits   = 1,
  align    = c("l", rep("r", 6)),
  caption  = paste0(
    "Declaration type for primary wage income (\\texttt{salmee}, flagged by \\texttt{typsal}) ",
    "and secondary self-employment income (\\texttt{salsee}, flagged by \\texttt{typsec}). ",
    "Net declarations have a gross-up factor applied: $\\times 1.30$ for \\texttt{salmee} and micro-entrepreneur \\texttt{salsee}; ",
    "$\\times 1.67$ for traditional TNS \\texttt{salsee}. ",
    "Sample: acteu = 1, age $\\geq$ 15, non-NA and non-sentinel (< 9,999,998) income value."
  ),
  label = "tab:gross_net_reporting"
) |>
  kable_styling(latex_options = c("hold_position"), font_size = 10)

out_tex <- file.path(output_dir, "table_gross_net_reporting.tex")
cat(as.character(ktbl), file = out_tex)
cat(paste0("  Table: ", basename(out_tex), "\n"))

write_standalone_tex(as.character(ktbl), sub("\\.tex$", "_standalone.tex", out_tex))
compile_pdf("gross_net_reporting", output_dir, file_prefix = "table")

cat("\n========================================\n")
cat("Gross vs net reporting analysis completed!\n")
cat("========================================\n")
