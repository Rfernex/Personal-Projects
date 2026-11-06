# ======= Aggregate ITS: shares of micro-entrepreneurs (micro_type) ============
# Same as its_extensive_margin_response.R for Wage + Wage, Wage + Micro, Wage only
# and Micro only (tab:its_combined in the thesis). OLS with Newey-West SEs (lag 5).
# ==============================================================================

# Project paths (set THESIS_CODE_ROOT or edit Code/paths.R)
if (!exists("CODE_ROOT")) source(file.path(Sys.getenv("THESIS_CODE_ROOT", "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis (Code)/Code"), "paths.R"))
cat("Starting ITS: extensive margin (WME + ME micro_type)...\n")

script_dir <- EMP_DIR
source(file.path(script_dir, "utils", "its_helpers.R"))

# Helper: run all variants for one micro target, writing to out_dir.
run_extensive_margin_micro <- function(target, out_dir) {
  configure_its(target)
  if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
  output_dir <<- out_dir   # run_its_variant reads output_dir from global scope

  cat(paste0("\n=== [", target, "] Baseline (total active population): 2015-Q1 to 2019-Q4 ===\n"))
  run_its_variant(
    list(col = primary_col, categories = primary_cats,
         label = primary_lbl, slug = paste0(its_slug_prefix, "main")),
    baseline_start, baseline_end, reform_date, "2015-Q1 to 2019-Q4",
    focus_cat = focus_cat_default, focus_slug = focus_slug_default
  )
}

# ======= Run for both targets ==================================================

run_extensive_margin_micro("WME", file.path(base_output_dir, "ITS_Aggregate"))
run_extensive_margin_micro("ME",  file.path(base_output_dir, "ITS_Aggregate"))

# Reset to WSE config (courtesy for scripts sourced after this one)
configure_its("WSE")
output_dir <<- file.path(base_output_dir, "ITS_Aggregate")

cat("\n========================================\n")
cat("ITS extensive margin (WME + ME) \u2014 completed!\n")
cat("  WME: output/ITS_Aggregate/graph_its_main       + table_its_main\n")
cat("  ME:  output/ITS_Aggregate/graph_its_me_main   + table_its_me_main\n")
cat("========================================\n")
