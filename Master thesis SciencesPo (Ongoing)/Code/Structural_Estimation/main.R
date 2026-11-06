# ======= Structural estimation: data preparation pipeline ======================
# Builds every input the GMM needs, from the EEC microdata to the ability draws.
# Run with: Rscript main.R
#
# What this file runs (in order):
#   Setup  : build df_arrow with Empirical_Analysis/main.R and add sector cost ratios
#   Step 0 : pre-reform worker panel                -> panel_pre_4state.parquet
#   Step 1 : filters, calibration scalars, sector   -> panel_step2_v6.parquet, calib_scalars_4state.json
#   Step 2 : net income shares rho for every worker -> panel_step2_v6.parquet (rewritten)
#   Step 3 : ability distributions by cell (MLE)    -> ability_params.json
#   Step 4 : wage disutility curvature (Chetty)     -> eta_w_v2.json
#   Step 5 : 25 frozen ability draws per worker     -> draws_4state_v2.parquet
#
# Not run from here (run them by hand, in this order, see README):
#   step3_heckman_w2.R (before Step 5), step12_lever1..6 (GMM starting values),
#   estimation_full.R, recover_full_se.R, build_its_targets.R, validation_real.R,
#   counterfactual.R, counterfactual_regime.R, sigma_cost_sweep.R
# ==============================================================================

# Project paths (set THESIS_CODE_ROOT or edit Code/paths.R)
if (!exists("CODE_ROOT")) source(file.path(Sys.getenv("THESIS_CODE_ROOT", "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis (Code)/Code"), "paths.R"))
cat("========================================\n")
cat("Structural Estimation pipeline\n")
cat("========================================\n\n")

# Folders used by the steps below
code_root      <- CODE_ROOT
empirical_main <- file.path(code_root, "Empirical_Analysis", "main.R")
structural_dir <- file.path(code_root, "Structural_Estimation")
output_dir     <- file.path(structural_dir, "Output")
data_dir       <- file.path(structural_dir, "Data")
for (d in c(output_dir, data_dir)) if (!dir.exists(d)) dir.create(d, recursive = TRUE)

# ======= Setup: df_arrow and sector cost ratios ================================
# Reuse df_arrow if it is already in memory, otherwise build it without the graphs
if (exists("df_arrow") && is.data.frame(df_arrow)) {
  cat("[Phase 0] Reusing df_arrow already in the session ",
      sprintf("(%s rows).\n", format(nrow(df_arrow), big.mark = ",")))
} else {
  cat("[Phase 0] Building df_arrow via Empirical_Analysis/main.R (BUILD_DF_ONLY)...\n")
  BUILD_DF_ONLY <- TRUE
  source(empirical_main)
  cat(sprintf("          df_arrow built: %s rows.\n", format(nrow(df_arrow), big.mark = ",")))
}

if (!require("pacman")) install.packages("pacman")
pacman::p_load(dplyr)

# Operating-cost ratio c_s = 1 - value-added rate (INSEE Esane 2023), by A10 sector.
# GI (trade) is refined into G / H / I later, in Step 1. AZ and missing sectors get NA.
cost_sector_map <- c(BE = 0.761, FZ = 0.685, GI = 0.843, JZ = 0.557, KZ = 0.480,
                     LZ = 0.480, MN = 0.480, OQ = 0.537, RU = 0.537)
map_cost_sector <- function(code) unname(cost_sector_map[as.character(code)])

# Hybrid micro-entrepreneurs take the cost ratio of their secondary (business) sector
df_arrow <- df_arrow |>
  mutate(
    cost_sector_main = map_cost_sector(nafg010n),
    cost_sector_sec  = map_cost_sector(nafg010pro2n),
    cost_sector = if_else(!is.na(micro_type) & micro_type == "Wage + Micro",
                          cost_sector_sec, cost_sector_main)
  )
cat(sprintf("          cost_sector created (combined non-NA: %s of %s rows).\n",
            format(sum(!is.na(df_arrow$cost_sector)), big.mark = ","),
            format(nrow(df_arrow), big.mark = ",")))

# ======= Steps 0 to 5 ===========================================================
# Setting STRUCT_SETUP_ONLY = TRUE before sourcing stops here (df_arrow only)
if (exists("STRUCT_SETUP_ONLY") && isTRUE(STRUCT_SETUP_ONLY)) {
  cat("\n[setup-only] STRUCT_SETUP_ONLY = TRUE -> df_arrow + cost_sector ready; ",
      "skipping structural steps.\n")
} else {

  # Print a banner and source one step script
  run_step <- function(label, script) {
    cat(sprintf("\n========================================\n%s\n  (%s)\n========================================\n",
                label, script))
    source(file.path(structural_dir, script))
  }

  # Step 0: one modal state per worker, hours, wages, hours bounds T and h_underline
  run_step("[Phase 1] Step 0 — build pre-reform panel (modal)", "step0_build_panel.R")

  # Step 1: sample checks, calibration scalars, GI sector refinement
  run_step("[Phase 2] Steps 1-2 — filters + GI refinement + income shares",
           "step1_2_modal_shares_v2.R")

  # Step 2: micro and reel net income shares for every worker (SE and WSE versions)
  run_step("[Phase 2b] Step 2 patch — rho imputation (SE & WSE)", "step2_rho_imputation.R")

  # Step 3: lognormal ability distributions by cell
  run_step("[Phase 3] Step 3 — ability parameters", "step3_ability_params.R")

  # Step 4: eta_w_1 from Chetty (2012), eta_w_2 is left to the GMM
  run_step("[Phase 4] Step 4 — eta_w calibration (Chetty eta_w_1; eta_w_2 to GMM)",
           "step4_eta_w_calibration.R")

  # Step 5: 25 ability draws per worker with a fixed seed (common random numbers)
  run_step("[Phase 5] Step 5 — ability draws (CRN)", "step5_draws.R")

  # Placeholder for robustness scripts (none are wired in yet)
  robustness_scripts <- character(0)
  if (length(robustness_scripts) == 0) {
    cat("\n[Phase 6] Robustness checks: none implemented yet (stubs listed in main.R).\n")
  } else {
    for (rb in robustness_scripts) run_step(paste0("[Phase 6] Robustness — ", rb), rb)
  }

  cat("\n========================================\n")
  cat("Structural Estimation pipeline complete.\n")
  cat("  Outputs in: ", data_dir, "\n")
  cat("========================================\n")
}
