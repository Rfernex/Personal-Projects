# ======== Structural Estimation — Main Pipeline =============================
# Orchestrates the full structural-estimation pipeline end to end. Run with
#   Rscript main.R
# Setup     : retrieve df_arrow from the Empirical_Analysis pipeline
#                      (BUILD_DF_ONLY) and add the sector cost-ratio columns.
# Step 0    : build the frozen pre-reform panel       -> panel_pre.parquet
#                      (step0_build_panel.R)
# Steps 1-2 : modal state + income shares             -> panel_step2_v2.parquet,
#                      (step1_2_modal_shares_v2.R)                 calib_scalars.json
# Step 3    : ability-distribution parameters         -> ability_params.json
#                      (step3_ability_params.R)

# =============================================================================

cat("========================================\n")
cat("Structural Estimation pipeline\n")
cat("========================================\n\n")

# ── Paths ─────────────────────────────────────────────────────────────────────
code_root      <- "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code"
empirical_main <- file.path(code_root, "Empirical_Analysis", "main.R")
structural_dir <- file.path(code_root, "Structural_Estimation")
output_dir     <- file.path(structural_dir, "Output")
data_dir       <- file.path(structural_dir, "Data")
for (d in c(output_dir, data_dir)) if (!dir.exists(d)) dir.create(d, recursive = TRUE)

# =============================================================================
# PHASE 0 — Setup: df_arrow (from Empirical_Analysis) + cost_sector
# =============================================================================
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

# Sector cost-ratio c_s = 1 - VA rate (INSEE ESANE 2023), A10 codes.
#   GI -> 0.843 (Trade, dominant; refined to G/H/I in Step 5 via nafg021)
#   MN -> 0.480 (Business services, dominant);  OQ -> 0.537 (Personal services)
#   AZ / "" / "00" / other -> NA
cost_sector_map <- c(BE = 0.761, FZ = 0.685, GI = 0.843, JZ = 0.557, KZ = 0.480,
                     LZ = 0.480, MN = 0.480, OQ = 0.537, RU = 0.537)
map_cost_sector <- function(code) unname(cost_sector_map[as.character(code)])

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

# =============================================================================
# PHASE 1-4 — Structural pipeline (skipped when sourced in setup-only mode)
# =============================================================================
if (exists("STRUCT_SETUP_ONLY") && isTRUE(STRUCT_SETUP_ONLY)) {
  cat("\n[setup-only] STRUCT_SETUP_ONLY = TRUE -> df_arrow + cost_sector ready; ",
      "skipping structural steps.\n")
} else {

  run_step <- function(label, script) {
    cat(sprintf("\n========================================\n%s\n  (%s)\n========================================\n",
                label, script))
    source(file.path(structural_dir, script))
  }

  # PHASE 1 — Step 0: build the frozen pre-reform panel (modal model_state +
  # modal-based anchor drops + demographics/cell).
  run_step("[Phase 1] Step 0 — build pre-reform panel (modal)", "step0_build_panel.R")

  # PHASE 2 — Steps 1-2: Table-1 filters, cell coverage, GI sector refinement,
  # calibration scalars, and the per-worker income shares.
  run_step("[Phase 2] Steps 1-2 — filters + GI refinement + income shares",
           "step1_2_modal_shares_v2.R")

  # PHASE 2b — Step 2 patch: counterfactual income shares for ALL workers
  # (rho_m/r_SE from primary sector, rho_m/r_WSE from secondary; 5-tier imputation
  # for the sector-less unemployed). Rewrites panel_step2_v2.parquet.
  run_step("[Phase 2b] Step 2 patch — rho imputation (SE & WSE)", "step2_rho_imputation.R")

  # PHASE 3 — Step 3: ability-distribution parameters.
  run_step("[Phase 3] Step 3 — ability parameters", "step3_ability_params.R")

  # PHASE 4 — Step 4: wage-disutility curvatures. eta_w_1 externally calibrated
  # (Chetty 2012 Hicksian); eta_w_2 deferred to the Step-7 GMM vector. The lagged
  # reduced-form regression (step4_eta_w.R) is retained as a robustness diagnostic
  # only (it halts by design — not in the main path).
  run_step("[Phase 4] Step 4 — eta_w calibration (Chetty eta_w_1; eta_w_2 to GMM)",
           "step4_eta_w_calibration.R")

  # PHASE 5 — Step 5: counterfactual ability draws (CRN, R=25 per worker).
  run_step("[Phase 5] Step 5 — ability draws (CRN)", "step5_draws.R")

  # PHASE 6 — Robustness / sensitivity checks (stubs; each will be its own script).
  #   * cost_ratio_micro_discount sweep   * kappa_vol sensitivity
  #   * GI dominant vs nafg021-refined     * wave-1 anchor vs modal-state
  #   * eta_w lagged-regression diagnostic (step4_eta_w.R)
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
