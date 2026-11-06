# ======= ITS robustness: shorter window (micro_type) ==========================
# Re-runs the aggregate ITS on 2016Q1-2019Q4 for the micro states.
# ==============================================================================

# Project paths (set THESIS_CODE_ROOT or edit Code/paths.R)
if (!exists("CODE_ROOT")) source(file.path(Sys.getenv("THESIS_CODE_ROOT", "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis (Code)/Code"), "paths.R"))
cat("========================================\n")
cat("ITS Robustness A: reduced window (WME + ME)\n")
cat(paste("Start:", Sys.time(), "\n"))
cat("========================================\n\n")

script_dir <- EMP_DIR
source(file.path(script_dir, "utils", "its_helpers.R"))

run_reduced_window_micro <- function(target, out_dir) {
  configure_its(target)
  if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
  output_dir <<- out_dir

  cat(paste0("\n=== [", target, "] Robust A: reduced window 2016-Q1 to 2019-Q4 ===\n"))
  run_its_variant(
    list(col = primary_col, categories = primary_cats,
         label = primary_lbl, slug = paste0(its_slug_prefix, "reduced_window")),
    reduced_start, baseline_end, reform_date, "2016-Q1 to 2019-Q4",
    focus_cat = focus_cat_default, focus_slug = focus_slug_default
  )
}

run_reduced_window_micro("WME", file.path(base_output_dir, "ITS_Aggregate_Robustness"))
run_reduced_window_micro("ME",  file.path(base_output_dir, "ITS_Aggregate_Robustness"))

configure_its("WSE")
output_dir <<- file.path(base_output_dir, "ITS_Aggregate_Robustness")

cat("\n========================================\n")
cat("ITS Robust A (reduced window, WME + ME) \u2014 completed!\n")
cat("  WME: graph_its_reduced_window    + table_its_reduced_window\n")
cat("  ME:  graph_its_me_reduced_window + table_its_me_reduced_window\n")
cat("========================================\n")
