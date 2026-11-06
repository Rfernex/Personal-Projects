# === ITS: Micro-regime selection among WSE (Wage + Self-Employed) workers =====
#
# Research question:
#   Among ALL workers classified as Wage + Independent (under indep_type),
#   did the 2018 auto-entrepreneur reform shift the probability of being
#   in the micro-entrepreneur regime (Wage + Micro) vs traditional independent?
#
# Outcome  : share of "Wage + Micro" within all Wage + Independent workers
#            Denominator = all indep_type == "Wage + Independent"
#            (wse_regime is non-NA for exactly this population)
# Variable : wse_regime (created in main_parquet_parallel.R)
#            "Wage + Micro"       = also micro_type == "Wage + Micro"
#            "Wage + Independent" = all other Wage + Independent workers
# Model    : Y_t = α + β1·t + β2·post_t + β3·P_t + quarter FE + ε
# Estimator: Prais-Winsten GLS with AR(1) | baseline 2015-Q1 to 2019-Q4
# Output   : Output/ITS_hybrid_micro_selection/
# =============================================================================

cat("Starting ITS: hybrid micro selection (WSE regime choice)...\n")

script_dir <- "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Empirical_Analysis"
source(file.path(script_dir, "utils", "its_helpers.R"))

out_dir <- file.path(base_output_dir, "ITS_hybrid_micro_selection")
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
output_dir <<- out_dir

configure_its("WSE_regime")

cat("\n=== [WSE_regime] Share of Wage+Micro among all Wage+Independent: 2015-Q1 to 2019-Q4 ===\n")
run_its_variant(
  list(col      = primary_col,
       categories = primary_cats,
       label    = primary_lbl,
       slug     = paste0(its_slug_prefix, "hybrid_regime")),
  baseline_start, baseline_end, reform_date,
  window_label   = "2015-Q1 to 2019-Q4",
  restrict_denom = TRUE,
  denom_label    = "all Wage + Independent workers (indep\\_type)",
  show_cats      = c("Wage + Micro")
)

# Reset to WSE config
configure_its("WSE")
output_dir <<- file.path(base_output_dir, "ITS")

cat("\n========================================\n")
cat("ITS hybrid micro selection (WSE regime) \u2014 completed!\n")
cat("  output/ITS_hybrid_micro_selection/\n")
cat("========================================\n")
