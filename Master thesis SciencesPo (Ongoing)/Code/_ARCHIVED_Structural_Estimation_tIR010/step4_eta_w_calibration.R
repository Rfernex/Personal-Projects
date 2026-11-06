# ==== Structural Estimation — Step 4 (v2): eta_w calibration =================
# The lagged-wage regressions (step4_eta_w.R) showed eta_w_1 / eta_w_2 are not
# identified from hours-wage variation under the 35h institutional norm. This
# replacement:
#   * eta_w_1: externally calibrated via Chetty (2012) Hicksian-to-Hicksian,
#              eta_w_1 = 1/epsilon_H_Chetty - sigma  (epsilon_H_Chetty = 0.33).
#   * eta_w_2: moved into the Step-7 GMM parameter vector with wide bounds.
# Output: eta_w_v2.json. The previous eta_w.json (if any) is left untouched.
# All reported eta values are COMPUTED from the formula (arithmetic logged).
# =============================================================================

cat("========================================\nStep 4 (v2): eta_w calibration\n========================================\n\n")
if (!require("pacman")) install.packages("pacman")
pacman::p_load(jsonlite)

data_dir <- "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Structural_Estimation_tIR010/Data"
calib <- jsonlite::read_json(file.path(data_dir, "calib_scalars.json"))$calib
sigma <- as.numeric(calib$sigma)                 # 0.7 baseline
sigma_grid <- seq(0.5, 1.0, by = 0.1)            # sensitivity grid

# ── STEP 1: eta_w_1 from the Chetty (2012) Hicksian mapping ─────────────────────
eps_H        <- 0.33   # Chetty (2012) unified Hicksian elasticity (delta=1% frictions)
eps_H_low    <- 0.28   # -> upper eta bound
eps_H_high   <- 0.54   # -> lower eta bound
inv_eps_H    <- 1 / eps_H

eta_w_1_baseline <- inv_eps_H - sigma
cat(sprintf("[D1] eta_w_1 baseline: 1/%.2f - %.1f = %.4f - %.1f = %.4f\n",
            eps_H, sigma, inv_eps_H, sigma, eta_w_1_baseline))

eta_w_1_grid <- inv_eps_H - sigma_grid           # pins Hicksian primitive at 0.33
cat("[D2] sigma-propagated eta_w_1 (= 1/0.33 - sigma):\n")
for (i in seq_along(sigma_grid))
  cat(sprintf("       sigma=%.1f -> %.4f\n", sigma_grid[i], eta_w_1_grid[i]))

eta_w_1_low  <- 1/eps_H_high - sigma             # epsilon_H = 0.54
eta_w_1_high <- 1/eps_H_low  - sigma             # epsilon_H = 0.28
cat(sprintf("[D3] Chetty bounds at sigma=%.1f: low = 1/%.2f - %.1f = %.4f ; high = 1/%.2f - %.1f = %.4f\n",
            sigma, eps_H_high, sigma, eta_w_1_low, eps_H_low, sigma, eta_w_1_high))

# ── STEP 2: eta_w_2 GMM bounds (estimated in Step 7, not here) ──────────────────
eta_w_2_lower <- 0.05
eta_w_2_upper <- 5.0
cat(sprintf("[D4] eta_w_2 moved to Step-7 GMM; bounds [%.2f, %.2f].\n", eta_w_2_lower, eta_w_2_upper))
cat("     Rationale: wide bounds span Chetty (2012) general-labor (~[0.5,3.5]) and\n")
cat("     Renna-Oaxaca high-elasticity secondary-job (<0.5, ->0) traditions.\n")

# ── CHECKPOINTS ─────────────────────────────────────────────────────────────────
if (!(eta_w_1_baseline > 0)) stop("CHK (a) failed: eta_w_1_baseline not positive.")
if (!all(eta_w_1_grid > 0))  stop("CHK (b) failed: a sigma-propagated eta_w_1 is not positive.")
if (!(eta_w_2_lower < eta_w_2_upper && eta_w_2_lower > 0 && eta_w_2_upper > 0))
  stop("CHK (c) failed: eta_w_2 bounds invalid.")
cat("[CHK] (a) baseline>0 OK | (b) all grid>0 OK | (c) bounds valid OK\n")
cat("[D5] Previous Step-4 regression outputs are preserved in the JSON record fields (transparency).\n")

# ── STEP 3: write eta_w_v2.json ─────────────────────────────────────────────────
r2 <- function(x) round(x, 2)
src_chetty <- paste("Chetty (2012) Econometrica 80(3), Table I p. 1003, unified bounds with",
                    "delta = 1 percent optimisation frictions. Hicksian-to-Hicksian mapping",
                    "with eta_w_1 = 1/epsilon_H_Chetty - sigma.")
out <- list(
  spec = "external_calibration_eta_w_1_GMM_eta_w_2",
  eta_w_1 = list(
    baseline_value   = r2(eta_w_1_baseline),
    baseline_sigma   = sigma,
    epsilon_H_Chetty = eps_H,
    source           = src_chetty,
    sigma_propagation = setNames(as.list(r2(eta_w_1_grid)),
                                 formatC(sigma_grid, format="f", digits=1)),
    chetty_bounds_at_baseline_sigma = list(
      low = r2(eta_w_1_low), high = r2(eta_w_1_high),
      epsilon_H_low = eps_H_high, epsilon_H_high = eps_H_low)
  ),
  eta_w_2 = list(
    status = "estimated_in_gmm",
    gmm_bounds = list(lower = eta_w_2_lower, upper = eta_w_2_upper),
    rationale = paste("Wide bounds accommodate both Chetty (2012) general-labor range and",
                      "Renna-Oaxaca high-elasticity secondary-job range. The data selects",
                      "within these bounds via the variance of log secondary hours among",
                      "constrained WW workers moment."),
    previous_regression_diagnostics_for_record = list(
      lagged_epsilon = -0.099, lagged_epsilon_se = 0.057, lagged_sample_n = 578L,
      note = paste("Lagged regression abandoned due to insufficient identification.",
                   "eta_w_2 now estimated jointly with other preference parameters in Step 7."))
  ),
  sigma_used = sigma,
  previous_step4_outputs_for_record = list(
    eta_w_1_lagged_regression = list(
      beta_1 = 0.0034, beta_1_se = 0.0052, sample_n = 32898L, share_at_35h_wave6 = 0.31,
      note = paste("Lagged regression abandoned due to insufficient identification.",
                   "eta_w_1 now externally calibrated from Chetty (2012)."))
  )
)
jsonlite::write_json(out, file.path(data_dir, "eta_w_v2.json"), auto_unbox=TRUE, pretty=TRUE, digits=6)
cat("\n[SAVE] eta_w_v2.json written.\n========================================\nStep 4 (v2) complete.\n========================================\n")
