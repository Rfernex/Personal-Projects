# =============================================================================
# cost_dispersion.R
# Inject within-sector cost-ratio dispersion into the self-employed income rates,
# WITHOUT modifying the protected draws file. Each worker's MEAN cost ratio stays
# at its Esane value (backed out from rho_r); only a per-class spread is added.
# Spread = the capped (most-dispersed unimodal) Beta from Figure 4 margin IQR.
# sigma_cost is a CALIBRATED INPUT, not a GMM parameter. CRN-seeded.
# =============================================================================
# Calibrated per-class Beta concentration nu (alpha=mean*nu, beta=(1-mean)*nu).
# class 1 nu=4.2, class 2 nu=2.5, class 3 nu=2.2 are the capped values from the
# Insee Reference 2021 taux-de-marge IQR; class 99 (catch-all) uses the class-2 cap.
NU_COST <- c(`1`=4.2, `2`=2.5, `3`=2.2, `99`=2.5)

apply_cost_dispersion <- function(dat, kap, tIR, sigma_cost = NULL, seed = 20260514, nu_map = NU_COST) {
  # sigma_cost: if supplied, the TARGET standard deviation of c (one global knob);
  #   per-worker Beta concentration nu_i = mean*(1-mean)/sigma_cost^2 - 1, floored at
  #   the unimodal cap. If NULL, falls back to the fixed per-class caps in nu_map.
  denom <- (1 - kap) * (1 - tIR)
  n <- nrow(dat)
  cls <- as.character(dat$abatement_class); cls[is.na(cls) | !cls %in% names(nu_map)] <- "99"
  nu  <- as.numeric(nu_map[cls])
  # one cost-efficiency uniform per (worker,draw) row; SE and WSE share it (same trait)
  set.seed(seed); u <- runif(n)
  draw_c <- function(rho_r_col) {
    ok <- is.finite(rho_r_col)
    c_old <- rep(NA_real_, n); c_old[ok] <- 1 - rho_r_col[ok] / denom
    c_old <- pmin(pmax(c_old, 1e-4), 1 - 1e-4)
    floor_nu <- 1 / pmin(c_old, 1 - c_old)          # min(alpha,beta)=1 (max feasible spread)
    if (is.null(sigma_cost)) {
      nu_i <- pmin(nu, floor_nu)
    } else {
      nu_raw <- c_old * (1 - c_old) / sigma_cost^2 - 1
      nu_i <- pmax(nu_raw, floor_nu)                # larger sigma_cost -> smaller nu -> more spread
    }
    a <- c_old * nu_i; b <- (1 - c_old) * nu_i
    cnew <- qbeta(u, a, b); cnew[!ok] <- NA_real_
    list(c_old = c_old, c_new = cnew)
  }
  out <- dat
  # ---- SE (primary sector) ----
  rSE <- draw_c(dat$rho_r_SE_i)
  wedge_SE <- 1 - rSE$c_old - dat$rho_m_SE_i           # micro wedge k + tIR(1-a), preserved
  out$rho_m_SE_i <- 1 - rSE$c_new - wedge_SE
  out$rho_r_SE_i <- (1 - rSE$c_new) * denom
  # ---- WSE (secondary sector) uses the SAME efficiency draw u ----
  if (all(c("rho_m_WSE_i","rho_r_WSE_i") %in% names(dat))) {
    rW <- draw_c(dat$rho_r_WSE_i)
    wedge_W <- 1 - rW$c_old - dat$rho_m_WSE_i
    out$rho_m_WSE_i <- 1 - rW$c_new - wedge_W
    out$rho_r_WSE_i <- (1 - rW$c_new) * denom
  }
  # guard: rates must stay finite and below 1; micro must be feasible where it was
  for (cc in c("rho_m_SE_i","rho_r_SE_i","rho_m_WSE_i","rho_r_WSE_i"))
    if (cc %in% names(out)) out[[cc]] <- pmin(out[[cc]], 0.999)
  attr(out, "cost_disp") <- list(seed = seed, nu = nu_map,
    frac_micro_win = mean((1.0 * out$rho_m_SE_i > out$rho_r_SE_i)[is.finite(out$rho_r_SE_i)], na.rm = TRUE))
  out
}
