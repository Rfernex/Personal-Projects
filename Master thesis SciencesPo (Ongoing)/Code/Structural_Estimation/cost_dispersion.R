# ======= Within-sector dispersion of the operating-cost ratio ======================
# With one cost ratio per sector, micro would never beat reel on rates (sector
# means sit above the break-even ratio). So each worker x draw gets their own cost
# ratio c, drawn from a Beta distribution centred on the sector mean with standard
# deviation sigma_cost (0.07 in the thesis, calibrated, not estimated).
# Example: in services (mean 0.60, break-even 0.45) a worker drawing c = 0.40 is
# better off under micro, one drawing c = 0.70 is better off under reel.
# The micro and reel net income shares are then recomputed with the new c.
# Uses a fixed seed. The draws file itself is left unchanged.
# ==============================================================================
# Fallback Beta concentration per sector class, used only when sigma_cost is NULL
NU_COST <- c(`1`=4.2, `2`=2.5, `3`=2.2, `99`=2.5)

apply_cost_dispersion <- function(dat, kap, tIR, sigma_cost = NULL, seed = 20260514, nu_map = NU_COST) {
  # sigma_cost = target standard deviation of c. The Beta concentration is
  # nu = c(1 - c) / sigma_cost^2 - 1, kept large enough for the Beta to stay unimodal.
  denom <- (1 - kap) * (1 - tIR)   # denominator of rho_r, used to back out c
  n <- nrow(dat)
  cls <- as.character(dat$abatement_class); cls[is.na(cls) | !cls %in% names(nu_map)] <- "99"
  nu  <- as.numeric(nu_map[cls])
  # One uniform per row, shared by the SE and WSE cost draws (same trait)
  set.seed(seed); u <- runif(n)
  # Back out the sector mean c from rho_r, then draw the worker's own c
  draw_c <- function(rho_r_col) {
    ok <- is.finite(rho_r_col)
    c_old <- rep(NA_real_, n); c_old[ok] <- 1 - rho_r_col[ok] / denom
    c_old <- pmin(pmax(c_old, 1e-4), 1 - 1e-4)
    floor_nu <- 1 / pmin(c_old, 1 - c_old)   # smallest nu that keeps the Beta unimodal
    if (is.null(sigma_cost)) {
      nu_i <- pmin(nu, floor_nu)
    } else {
      nu_raw <- c_old * (1 - c_old) / sigma_cost^2 - 1
      nu_i <- pmax(nu_raw, floor_nu)   # larger sigma_cost -> smaller nu -> more spread
    }
    a <- c_old * nu_i; b <- (1 - c_old) * nu_i
    cnew <- qbeta(u, a, b); cnew[!ok] <- NA_real_
    list(c_old = c_old, c_new = cnew)
  }
  out <- dat
  # Solo shares (main sector): keep the micro tax wedge, replace the cost
  rSE <- draw_c(dat$rho_r_SE_i)
  wedge_SE <- 1 - rSE$c_old - dat$rho_m_SE_i   # kappa_m + t_IR (1 - a), unchanged
  out$rho_m_SE_i <- 1 - rSE$c_new - wedge_SE
  out$rho_r_SE_i <- (1 - rSE$c_new) * denom
  # Hybrid shares (secondary sector), same uniform draw
  if (all(c("rho_m_WSE_i","rho_r_WSE_i") %in% names(dat))) {
    rW <- draw_c(dat$rho_r_WSE_i)
    wedge_W <- 1 - rW$c_old - dat$rho_m_WSE_i
    out$rho_m_WSE_i <- 1 - rW$c_new - wedge_W
    out$rho_r_WSE_i <- (1 - rW$c_new) * denom
  }
  # Shares cannot reach 1
  for (cc in c("rho_m_SE_i","rho_r_SE_i","rho_m_WSE_i","rho_r_WSE_i"))
    if (cc %in% names(out)) out[[cc]] <- pmin(out[[cc]], 0.999)
  attr(out, "cost_disp") <- list(seed = seed, nu = nu_map,
    frac_micro_win = mean((1.0 * out$rho_m_SE_i > out$rho_r_SE_i)[is.finite(out$rho_r_SE_i)], na.rm = TRUE))
  out
}
