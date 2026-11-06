# ======= ITS robustness: placebo reform date (indep_type) =====================
# Fits the same model with a fake reform in 2016Q1 on pre-reform data only
# (2014Q2-2017Q4). A real effect should not show up at the fake date.
# ==============================================================================

# Project paths (set THESIS_CODE_ROOT or edit Code/paths.R)
if (!exists("CODE_ROOT")) source(file.path(Sys.getenv("THESIS_CODE_ROOT", "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis (Code)/Code"), "paths.R"))
cat("========================================\n")
cat("ITS Robustness B: placebo reform dates (WSE + SE)\n")
cat(paste("Start:", Sys.time(), "\n"))
cat("========================================\n\n")

script_dir <- EMP_DIR
source(file.path(script_dir, "utils", "its_helpers.R"))

placebo_specs <- list(
  "2016-Q1 (placebo)" = list(
    break_date = as.Date("2016-01-01"),
    win_start  = placebo_start,
    win_end    = as.Date("2017-12-31")
  ),
  "2018-Q1 (true)" = list(
    break_date = reform_date,
    win_start  = reduced_start,    # symmetric +/- 2yr window (2016-Q1 to 2019-Q4)
    win_end    = baseline_end
  )
)

run_placebo <- function(target, out_dir) {
  configure_its(target)
  if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
  output_dir <<- out_dir

  cat(paste0("\n=== [", target, "] Robust B: placebo reform dates ===\n"))
  cat(paste0("  [", primary_col, " \u2014 ", target, " placebo]\n"))

  placebo_res <- lapply(placebo_specs, function(spec) {
    panel <- build_panel(df_arrow, primary_col, primary_cats,
                         spec$win_start, spec$win_end, spec$break_date)
    setNames(
      lapply(primary_cats, function(cn) fit_its_pw(panel, cn, spec$break_date)),
      primary_cats
    )
  })

  p_placebo <- make_its_plot(
    placebo_res[["2016-Q1 (placebo)"]],
    primary_cats, cat_colors_map[primary_cats],
    primary_col, paste0("placebo break: 2016-Q1 [", target, "]"),
    as.Date("2016-01-01"), "2014-Q2 to 2017-Q4 (pre-treatment only)"
  )
  out_g_placebo <- file.path(out_dir, paste0("graph_its_", its_slug_prefix, "placebo.png"))
  ggsave(out_g_placebo, plot = p_placebo, width = 12, height = 6, dpi = 300)
  cat(paste0("    Graph:  ", basename(out_g_placebo), "\n"))

  slug_main <- paste0(its_slug_prefix, "main")
  write_placebo_table(placebo_res, primary_cats, primary_col,
                      primary_lbl, slug_main, out_dir)
  compile_pdf(paste0("placebo_", slug_main), out_dir, file_prefix = "table")
}

run_placebo("WSE", file.path(base_output_dir, "ITS_Aggregate_Robustness"))
run_placebo("SE",  file.path(base_output_dir, "ITS_Aggregate_Robustness"))

configure_its("WSE")
output_dir <<- file.path(base_output_dir, "ITS_Aggregate_Robustness")

cat("\n========================================\n")
cat("ITS Robust B (placebo, WSE + SE) \u2014 completed!\n")
cat("  WSE: graph_its_placebo   + table_placebo_main\n")
cat("  SE:  graph_its_se_placebo + table_placebo_se_main\n")
cat("========================================\n")
