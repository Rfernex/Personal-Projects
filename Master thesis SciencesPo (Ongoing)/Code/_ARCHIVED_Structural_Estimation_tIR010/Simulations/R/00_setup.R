# ============================================================================
#  4-STATE MODEL — SYNTHETIC SIMULATION SANDBOX :: 00_setup.R
#
#  Shared engine for all simulation scripts. Lets you build SYNTHETIC workers
#  with hand-chosen abilities (no confidential EEC data), solve the current
#  4-state model on them, and recover V_j, P_j, optimal hours and regime tags.
#
#  Mirrors the structure of the (outdated) Julia suite: types/workers + a
#  solve wrapper + a 6-category dominant-state coding for the heatmaps.
#
#  UNITS in the current model (DIFFERENT from the old Julia model):
#    * abilities are LOG abilities: w1 = exp(log_aW), w2 = exp(log_aW2),
#      mean hourly entrepreneurial revenue mu_y = exp(log_aSE + 0.5*sigma_y^2).
#    * hours are ANNUAL (T ~ 3848, underline_h ~ 468); the old model was weekly.
#    * the income lognormal is integrated by 9-node Gauss-Hermite INSIDE the
#      solver, so one synthetic worker = ONE row (no Monte-Carlo income draws).
#    * disutility is scaled by the externally calibrated `a` (in ext$a).
#    * entrepreneurial income shares rho^m, rho^r come from the SECTOR (cost
#      ratio c, abatement a_s, contribution rates) via rho_from_sector().
#
#  Read-only on Data/. Figures from the other scripts land in Simulations/Outputs/.
# ============================================================================
if (!require("pacman")) install.packages("pacman")
pacman::p_load(arrow, dplyr, jsonlite, statmod, ggplot2, tidyr, scales)

SIM_DIR    <- "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Structural_Estimation_tIR010/Simulations"
STRUCT_DIR <- dirname(SIM_DIR)
DATA_DIR   <- file.path(STRUCT_DIR, "Data")
OUT_DIR    <- file.path(SIM_DIR, "Outputs")
dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)
source(file.path(STRUCT_DIR, "step6_inner_solver.R"))   # solve_inner() (self-test not run when sourced)

# ── calibration / external scalars (read-only) ──────────────────────────────
.calib <- read_json(file.path(DATA_DIR, "calib_scalars_4state.json"))$calib
.ap    <- read_json(file.path(DATA_DIR, "ability_params_v3.json"))
SIGMA   <- as.numeric(.calib$sigma)
S2Y     <- as.numeric(.ap$scalars$sigma_y_sq)
.gh     <- statmod::gauss.quad(9, "hermite")
EXT <- list(sigma = SIGMA, eta_w_1 = as.numeric(.calib$eta_w_1), sigma_y_sq = S2Y,
            T = as.numeric(.calib$T), underline_h = as.numeric(.calib$underline_h),
            a = as.numeric(.calib$a), gh_z = .gh$nodes, gh_w = .gh$weights)

# Reform thresholds (annual turnover ceiling, euros). BNC services pre/post 2018.
M0_DEFAULT <- 33200      # pre-reform
M1_DEFAULT <- 70000      # post-reform

# BASELINE preference vector (reasonable; delta_SE = 0 = no ability shift).
BASELINE_THETA <- list(gamma = 1.0, gamma_MH = 0.3, phi = 0.7, eta_w_2 = 1.5,
                       eta_se = 2.0, S_L = 200, S_H = 500, tau = 0.10, delta_SE = 0)

# ── 6-category dominant-state coding + palette (matches the Julia suite) ─────
STATE_CODE_LABELS <- c("W", "WW", "WSE (micro)", "WSE (reel)", "SE (micro)", "SE (reel)")
STATE_CODE_COLORS <- c("W"           = "#4682B4",  # steelblue
                       "WW"          = "#FF8C00",  # darkorange
                       "WSE (micro)" = "#2E8B57",  # seagreen
                       "WSE (reel)"  = "#32CD32",  # limegreen
                       "SE (micro)"  = "#DC143C",  # crimson
                       "SE (reel)"   = "#DA70D6")  # orchid
STATE4_COLORS <- c(W = "#4682B4", WW = "#FF8C00", WSE = "#2E8B57", SE = "#DC143C")

# ── sector -> entrepreneurial income shares rho^m, rho^r (thesis eq. 10) ─────
#   rho^m = 1 - c - [kappa_m + t_IR*(1 - a_s)]      (micro: flat abatement a_s)
#   rho^r = (1 - c)*(1 - kappa_r)*(1 - t_IR)        (reel: deduct real costs c)
rho_from_sector <- function(c_cost, a_s, kappa_m, kappa_r = 0.45, t_IR = 0.15) {
  list(rho_m = 1 - c_cost - (kappa_m + t_IR * (1 - a_s)),
       rho_r = (1 - c_cost) * (1 - kappa_r) * (1 - t_IR))
}
# A few representative sectors (cost ratio c from ESANE; a_s/kappa_m from statute).
SECTORS <- list(
  services_BIC = list(c_cost = 0.50, a_s = 0.50, kappa_m = 0.220),  # rho^m ~ rho^r
  retail_BIC   = list(c_cost = 0.30, a_s = 0.71, kappa_m = 0.128),  # micro strongly favoured
  liberal_BNC  = list(c_cost = 0.45, a_s = 0.34, kappa_m = 0.220)   # reel favoured (low abatement)
)
DEFAULT_SECTOR <- "services_BIC"

# ── synthetic-worker builder ────────────────────────────────────────────────
# Give it interpretable inputs; it returns a solver-ready data.frame (one row
# per worker). Vectorised: pass vectors for w1/w2/mu_y/etc. to build a grid.
#   w1     : primary hourly wage (euros/hr)         -> log_aW  = log(w1)
#   w2     : secondary hourly wage (euros/hr)        -> log_aW2 = log(w2)
#   mu_y   : MEAN hourly entrepreneurial revenue     -> log_aSE = log(mu_y) - s2y/2
#   constrained : 0 (hours chosen) / 1 (primary hours fixed at h_pri)
#   h_pri  : fixed annual primary hours if constrained
#   M      : annual micro turnover ceiling -> bar_m = M / mu_y
#   sector : name in SECTORS (sets rho^m, rho^r for both SE and WSE legs)
make_workers <- function(w1, mu_y, w2 = 10, constrained = 0L, h_pri = 1820,
                         M = M0_DEFAULT, sector = DEFAULT_SECTOR, label = NULL) {
  n <- max(length(w1), length(mu_y), length(w2), length(constrained))
  rec <- function(x) if (length(x) == 1) rep(x, n) else x
  w1 <- rec(w1); mu_y <- rec(mu_y); w2 <- rec(w2)
  constrained <- as.integer(rec(constrained)); h_pri <- rec(h_pri); M <- rec(M)
  sec <- SECTORS[[sector]]; r <- rho_from_sector(sec$c_cost, sec$a_s, sec$kappa_m)
  data.frame(
    individual_id = if (is.null(label)) sprintf("S%05d", seq_len(n)) else label,
    draw_id = 1L, model_state = "W",
    log_aW = log(w1), log_aW2 = log(w2), log_aSE = log(mu_y) - 0.5 * S2Y,
    mu_y = mu_y, bar_m = M / mu_y, constrained = constrained,
    h_pri_ann_mean = h_pri,
    rho_m_SE_i = r$rho_m, rho_r_SE_i = r$rho_r,
    rho_m_WSE_i = r$rho_m, rho_r_WSE_i = r$rho_r,
    stringsAsFactors = FALSE)
}

# ── solve wrapper: returns the worker frame augmented with V/P/hours/regime ──
# Adds dom_state (argmax of P) and state_code (1..6 with the micro/reel split).
solve_workers <- function(theta, workers) {
  o <- solve_inner(theta, workers, EXT)$out
  P <- as.matrix(o[, c("P_W","P_WW","P_WSE","P_SE")])
  dom <- max.col(P, ties.method = "first")          # 1=W 2=WW 3=WSE 4=SE
  code <- ifelse(dom == 1L, 1L,
          ifelse(dom == 2L, 2L,
          ifelse(dom == 3L, ifelse(o$regime_model_WSE == "micro", 3L, 4L),
                            ifelse(o$regime_model_SE  == "micro", 5L, 6L))))
  cbind(workers,
        o[, c("V_W","V_WW","V_WSE","V_SE","P_W","P_WW","P_WSE","P_SE",
              "h_w1_in_W","h_w2_in_WW","h_w1_in_WSE","h_se_in_WSE","h_se_in_SE",
              "regime_model_SE","regime_model_WSE")],
        dom_state = factor(c("W","WW","WSE","SE")[dom], levels = c("W","WW","WSE","SE")),
        state_code = factor(STATE_CODE_LABELS[code], levels = STATE_CODE_LABELS))
}

# extri-weighted (or unweighted) aggregate predicted shares from a solved frame
agg_shares <- function(solved, w = NULL) {
  if (is.null(w)) w <- rep(1, nrow(solved))
  c(W = weighted.mean(solved$P_W, w),  WW = weighted.mean(solved$P_WW, w),
    WSE = weighted.mean(solved$P_WSE, w), SE = weighted.mean(solved$P_SE, w))
}

cat(sprintf("[00_setup] engine ready. sigma=%.2f a=%.3g s2y=%.3f T=%.0f uh=%.0f ; sectors: %s\n",
            SIGMA, EXT$a, S2Y, EXT$T, EXT$underline_h, paste(names(SECTORS), collapse=", ")))
