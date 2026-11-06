# === ITS: Micro-regime selection among SE (Self-Employed only) workers ========
#
# Research question:
#   Among ALL workers classified as Independent only (under indep_type),
#   did the 2018 auto-entrepreneur reform shift the probability of being
#   in the micro-entrepreneur regime (Micro only) vs traditional independent?
#
# Outcome  : share of "Micro only" within all Independent only workers
#            Denominator = all indep_type == "Independent only"
#            (se_regime is non-NA for exactly this population)
# Variable : se_regime (created in main_parquet_parallel.R)
#            "Micro only"       = also micro_type == "Micro only"
#            "Independent only" = all other Independent only workers
# Model    : Y_t = α + β1·t + β2·post_t + β3·P_t + quarter FE + ε
# Estimator: Prais-Winsten GLS with AR(1) | baseline 2015-Q1 to 2019-Q4
# Output   : Output/ITS_micro_selection/
# =============================================================================

cat("Starting ITS: micro selection (SE regime choice)...\n")

script_dir <- "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Empirical_Analysis"
source(file.path(script_dir, "utils", "its_helpers.R"))

out_dir <- file.path(base_output_dir, "ITS_micro_selection")
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
output_dir <<- out_dir

configure_its("SE_regime")

cat("\n=== [SE_regime] Share of Micro only among all Independent only: 2015-Q1 to 2019-Q4 ===\n")
run_its_variant(
  list(col       = primary_col,
       categories = primary_cats,
       label     = primary_lbl,
       slug      = paste0(its_slug_prefix, "se_regime")),
  baseline_start, baseline_end, reform_date,
  window_label   = "2015-Q1 to 2019-Q4",
  restrict_denom = TRUE,
  denom_label    = "all Independent only workers (indep\\_type)",
  focus_cat      = focus_cat_default,
  focus_slug     = focus_slug_default
)

# Reset to WSE config
configure_its("WSE")
output_dir <<- file.path(base_output_dir, "ITS")

cat("\n========================================\n")
cat("ITS micro selection (SE regime) \u2014 completed!\n")
cat("  output/ITS_micro_selection/\n")
cat("========================================\n")
