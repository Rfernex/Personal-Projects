# ======= Step 6: inner solver (the model itself) ==================================
# For a given parameter vector theta, and for every worker x draw row, this file
#   1. finds optimal hours in each of the four states W, WW, WSE, SE
#      (and, for SE and WSE, under both the micro and the reel regime),
#   2. computes the value V of each state at those hours,
#   3. turns the four values into logit choice probabilities.
# It is called at every step of the GMM search, so it is fully vectorised.
# Abilities never change here, only theta does.
#
# How each state is solved:
#   W   : closed form (or observed hours if the worker is hours-constrained)
#   WW  : one equation in h_w2 if constrained, two equations (Newton) otherwise
#   SE  : one equation in h_se per regime, solved by bisection, with the micro
#         hours capped at bar_m. The expectation over revenue luck has a closed form.
#   WSE : same as WW but the business income is risky, so the expectation is a
#         9-point Gauss-Hermite average over revenue luck
# Example: for a W worker with w1 = 15 euros/h, sigma = 0.9 and eta_w_1 = 2.13,
# optimal hours solve 15^0.1 h^-0.9 = a h^2.13, which gives about 1,900 hours a year.
# ==============================================================================

# Project paths (set THESIS_CODE_ROOT or edit Code/paths.R)
if (!exists("CODE_ROOT")) source(file.path(Sys.getenv("THESIS_CODE_ROOT", "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis (Code)/Code"), "paths.R"))
# Use one BLAS thread per process so that forking (mclapply) is safe on macOS
Sys.setenv(VECLIB_MAXIMUM_THREADS = "1", OMP_NUM_THREADS = "1")

if (!require("pacman")) install.packages("pacman")
pacman::p_load(arrow, dplyr, jsonlite, statmod)

# ======= Numerical helpers ========================================================
# Bisection on many rows at once, for a function g(h) that decreases in h.
# Returns the root, or a bound when g has the same sign over the whole interval.
vsolve1d <- function(g, lo, hi, iters = 60) {
  glo <- g(lo); ghi <- g(hi)
  at_lo <- !is.finite(glo) | glo <= 0
  at_hi <-  is.finite(ghi) & ghi >= 0
  a <- lo; b <- hi
  for (k in seq_len(iters)) {
    m <- 0.5 * (a + b); gm <- g(m)
    pos <- is.finite(gm) & gm > 0
    a <- ifelse(pos, m, a); b <- ifelse(pos, b, m)
  }
  h <- 0.5 * (a + b)
  h <- ifelse(at_hi, hi, h); h <- ifelse(at_lo, lo, h)
  h
}

# Newton's method in two unknowns on many rows at once, with bounds.
# b2hi_fun(x1) gives the upper bound of x2 (it depends on x1 through the time budget).
vsolve2d <- function(Ffun, x1, x2, b1lo, b1hi, b2lo, b2hi_fun, iters = 100, tol = 1e-6) {
  conv <- rep(FALSE, length(x1))
  for (k in seq_len(iters)) {
    Fx <- Ffun(x1, x2); nrm <- sqrt(Fx$F1^2 + Fx$F2^2)
    conv <- conv | (is.finite(nrm) & nrm < tol)
    if (all(conv)) break
    h1 <- pmax(abs(x1), 1) * 1e-5; h2 <- pmax(abs(x2), 1) * 1e-5
    Fp1 <- Ffun(x1 + h1, x2); Fm1 <- Ffun(x1 - h1, x2)
    Fp2 <- Ffun(x1, x2 + h2); Fm2 <- Ffun(x1, x2 - h2)
    J11 <- (Fp1$F1 - Fm1$F1)/(2*h1); J21 <- (Fp1$F2 - Fm1$F2)/(2*h1)
    J12 <- (Fp2$F1 - Fm2$F1)/(2*h2); J22 <- (Fp2$F2 - Fm2$F2)/(2*h2)
    det <- J11*J22 - J12*J21
    d1 <- -( J22*Fx$F1 - J12*Fx$F2)/det
    d2 <- -(-J21*Fx$F1 + J11*Fx$F2)/det
    upd <- !conv & is.finite(d1) & is.finite(d2) & is.finite(det) & abs(det) > 1e-300
    x1 <- ifelse(upd, x1 + d1, x1); x2 <- ifelse(upd, x2 + d2, x2)
    x1 <- pmin(pmax(x1, b1lo), b1hi)
    x2 <- pmin(pmax(x2, b2lo), b2hi_fun(x1))
  }
  Fx <- Ffun(x1, x2)
  list(x1 = x1, x2 = x2, conv = conv | (is.finite(sqrt(Fx$F1^2+Fx$F2^2)) & sqrt(Fx$F1^2+Fx$F2^2) < tol))
}

# ======= Precompute: everything that does not depend on theta ======================
# Built once and reused at every GMM step. The largest object is Y, the n x 9
# matrix of revenue outcomes at the 9 Gauss-Hermite nodes.
precompute_inner <- function(dat, ext) {
  s <- ext$sigma; s2y <- ext$sigma_y_sq; om <- 1 - s
  sy <- sqrt(s2y); z <- ext$gh_z
  rho_m_SE <- dat$rho_m_SE_i; rho_r_SE <- dat$rho_r_SE_i
  muY <- exp(dat$log_aSE + 0.5 * s2y)
  list(
    n         = nrow(dat),
    w1        = exp(dat$log_aW),
    w2        = exp(dat$log_aW2),
    muY_om    = muY^om,
    se_const  = exp(-0.5 * s * om * s2y),
    Y         = exp(outer(dat$log_aSE, sqrt(2) * sy * z, "+")),   # n x 9: revenue per hour at each quadrature node
    barh      = dat$h_pri_ann_mean,
    cons      = !is.na(dat$constrained) & dat$constrained == 1L,
    barM      = dat$bar_m,
    rho_m_SE  = rho_m_SE, rho_r_SE = rho_r_SE,
    rho_m_WSE = dat$rho_m_WSE_i, rho_r_WSE = dat$rho_r_WSE_i,
    feas_m    = is.finite(rho_m_SE) & rho_m_SE > 0,
    feas_r    = is.finite(rho_r_SE) & rho_r_SE > 0
  )
}

# Keep only rows ii of a precompute object (used by the parallel wrapper)
subset_pre <- function(pre, ii) list(
  n=length(ii), w1=pre$w1[ii], w2=pre$w2[ii], muY_om=pre$muY_om[ii],
  se_const=pre$se_const, Y=pre$Y[ii, , drop=FALSE], barh=pre$barh[ii],
  cons=pre$cons[ii], barM=pre$barM[ii], rho_m_SE=pre$rho_m_SE[ii], rho_r_SE=pre$rho_r_SE[ii],
  rho_m_WSE=pre$rho_m_WSE[ii], rho_r_WSE=pre$rho_r_WSE[ii], feas_m=pre$feas_m[ii], feas_r=pre$feas_r[ii])

# ======= The solver =================================================================
# theta: gamma, gamma_MH, phi, eta_w_2, eta_se, S_L, S_H, tau, delta_SE
# dat  : rows of the Step 5 draws
# ext  : calibrated values (sigma, eta_w_1, sigma_y_sq, T, underline_h, a, quadrature nodes)
# pre  : output of precompute_inner (built here if missing)
solve_inner <- function(theta, dat, ext, verbose = FALSE, pre = NULL, warm = NULL) {
  g_  <- theta$gamma; gMH <- theta$gamma_MH; phi <- theta$phi
  ew2 <- theta$eta_w_2; ese <- theta$eta_se; SL <- theta$S_L; SH <- theta$S_H; tau <- theta$tau
  dSE <- if (is.null(theta$delta_SE)) 0 else theta$delta_SE   # selection shift on log entrepreneurial ability
  s   <- ext$sigma; ew1 <- ext$eta_w_1; s2y <- ext$sigma_y_sq
  Tcap <- ext$T; uh <- ext$underline_h; om <- 1 - s   # om = 1 - sigma
  gwn <- ext$gh_w / sqrt(pi); z <- ext$gh_z; sy <- sqrt(s2y)

  # Disutility scale a (chi in the thesis), calibrated outside the GMM
  a <- ext$a

  uu      <- function(c) ifelse(c > 0, c^om / om, -Inf)
  psi_w1  <- function(h) a * h^(1 + ew1) / (1 + ew1)   # disutility of main-job hours

  if (is.null(pre)) pre <- precompute_inner(dat, ext)
  n    <- pre$n
  w1   <- pre$w1; w2 <- pre$w2
  barh <- pre$barh
  cons <- pre$cons   # hours-constrained workers keep their observed main hours
  # delta_SE moves every worker's log entrepreneurial ability by the same amount.
  # Revenue nodes scale by exp(delta_SE) and the hours cap bar_m = M0 / mu_y by exp(-delta_SE).
  barM <- pre$barM * exp(-dSE)   # NA stays NA
  Y    <- pre$Y * exp(dSE)

  # Effective solo returns R_m (micro) and R_r (reel): expected utility per unit of
  # h^(1-sigma), including the risk penalty exp(-sigma (1-sigma) sigma_y^2 / 2).
  # A regime is infeasible when its net income share is not positive.
  base_m <- (1 + tau) * pre$rho_m_SE   # micro keeps (1 + tau) x rho_m per euro of turnover
  feas_m <- pre$feas_m; feas_r <- pre$feas_r
  Rm <- ifelse(feas_m, base_m^om       * pre$muY_om * pre$se_const * exp(om*dSE), NA_real_)
  Rr <- ifelse(feas_r, pre$rho_r_SE^om * pre$muY_om * pre$se_const * exp(om*dSE), NA_real_)


  # ======= W: wage only =======
  h_w1_uncons <- pmin(pmax((w1^om / a)^(1/(ew1 + s)), uh), Tcap)   # solves w1^(1-sigma) h^-sigma = a h^eta_w_1
  h_w1_W <- ifelse(cons, barh, h_w1_uncons)
  V_W <- uu(w1 * h_w1_W) - psi_w1(h_w1_W)

  # ======= WW: two wage jobs =======
  # gamma_MH is a fixed utility cost of holding two jobs. It is subtracted from the
  # value at the end, so it never enters the hours conditions.
  # Constrained workers: main hours fixed, solve for second-job hours
  g_ww_c <- function(h2) w2 * (w1*barh + w2*h2)^(-s) - a * h2^ew2
  h_w2_c <- vsolve1d(g_ww_c, rep(uh, n), pmax(Tcap - barh, uh + 1e-6))
  # Unconstrained workers: solve both hours conditions jointly by Newton
  F_ww <- function(x1, x2) {
    c <- w1*x1 + w2*x2; mu <- (c)^(-s)
    list(F1 = w1*mu - a*x1^ew1, F2 = w2*mu - a*x2^ew2)
  }
  init1 <- ifelse(is.na(barh), h_w1_uncons, barh); init1 <- pmin(pmax(init1, uh), Tcap - uh)
  # Start Newton from the previous solution when one is supplied (faster)
  ww_i1 <- init1; ww_i2 <- pmin(pmax((Tcap - init1)/2, uh), Tcap - init1)
  if (!is.null(warm)) { ww_i1 <- pmin(pmax(warm$ww1, uh), Tcap - uh)
                        ww_i2 <- pmin(pmax(warm$ww2, uh), pmax(Tcap - ww_i1, uh)) }
  sol_ww <- vsolve2d(F_ww, ww_i1, ww_i2,
                     uh, Tcap - uh, uh, function(x1) pmax(Tcap - x1, uh))
  # Keep the Newton solution only if it converged strictly inside the bounds
  iF <- F_ww(sol_ww$x1, sol_ww$x2); inorm <- sqrt(iF$F1^2 + iF$F2^2)
  interior_ok <- sol_ww$conv & is.finite(inorm) & inorm < 1e-6 &
                 sol_ww$x1 > uh & sol_ww$x2 > uh & (sol_ww$x1 + sol_ww$x2) < (Tcap - uh)
  # Otherwise look for a corner where h_w1 + h_w2 = T (alpha = share of T in the main job)
  g_corner_ww <- function(al){ c <- Tcap*(w1*al + w2*(1-al))
    (w1 - w2)*c^(-s) - a*(al*Tcap)^ew1 + a*((1-al)*Tcap)^ew2 }
  al_ww <- vsolve1d(g_corner_ww, rep(uh/Tcap, n), rep(1 - uh/Tcap, n))
  h_w1_cor <- al_ww*Tcap; h_w2_cor <- (1-al_ww)*Tcap
  # Pick the right solution for each row
  h_w1_WW <- ifelse(cons, barh, ifelse(interior_ok, sol_ww$x1, h_w1_cor))
  h_w2_WW <- ifelse(cons, h_w2_c, ifelse(interior_ok, sol_ww$x2, h_w2_cor))
  regime_WW_solver <- ifelse(cons | interior_ok, "interior", "corner")
  c_WW <- w1*h_w1_WW + w2*h_w2_WW
  V_WW <- uu(c_WW) - psi_w1(h_w1_WW) - a * h_w2_WW^(1 + ew2)/(1 + ew2) - gMH   # fixed cost of holding two jobs
  V_WW <- ifelse(is.finite(V_WW), V_WW, -Inf)   # -Inf only if every method failed
  conv_ww <- is.finite(V_WW)

  # ======= SE: solo entrepreneur, best of micro and reel =======
  # Micro hours cannot exceed the cap bar_m (keeps expected turnover under M)
  capM <- pmin(ifelse(is.na(barM), Tcap, barM), Tcap)
  g_se_m <- function(h) Rm * h^(-s) - a*g_ * (h + SL)^ese
  g_se_r <- function(h) Rr * h^(-s) - a*g_ * (h + SH)^ese
  h_se_m <- vsolve1d(g_se_m, rep(1e-6, n), pmax(capM, 1e-6))
  h_se_r <- vsolve1d(g_se_r, rep(1e-6, n), rep(Tcap, n))
  h_se_m <- ifelse(feas_m, h_se_m, 0); h_se_r <- ifelse(feas_r, h_se_r, 0)
  V_SE_m <- ifelse(feas_m, Rm * h_se_m^om/om - a*g_*(h_se_m + SL)^(1+ese)/(1+ese), -Inf)
  V_SE_r <- ifelse(feas_r, Rr * h_se_r^om/om - a*g_*(h_se_r + SH)^(1+ese)/(1+ese), -Inf)
  regime_SE <- ifelse(V_SE_m > V_SE_r, "micro", "reel")
  V_SE   <- pmax(V_SE_m, V_SE_r)
  h_se_SE <- ifelse(V_SE_m > V_SE_r, h_se_m, h_se_r)

  # ======= WSE: wage job + business, best of micro and reel =======
  # Business hours cost phi times what they cost a solo entrepreneur (variety taste)
  coef_g <- g_ * phi   # gamma_MH is subtracted from V_WSE below
  solve_wse_branch <- function(rho_g, S_g, cap_extra, warm1 = NULL, warm2 = NULL) {
    # rho_g: net income share of the regime, S_g: its fixed cost, cap_extra: hours cap
    cons_mat <- function(hw1, hse) outer(w1*hw1, rep(1,length(z))) + (rho_g*hse) * Y
    # Constrained workers: main hours fixed, one condition in h_se.
    # E[...] is a 9-node Gauss-Hermite average: (n x 9 matrix) %*% weights.
    # Note: the cap below is min(bar_m, T) and does not subtract the fixed main hours.
    g_se_c <- function(hse) {
      C <- (w1*barh) + (rho_g*hse) * Y
      as.vector((C^(-s) * Y) %*% gwn) * rho_g - a*coef_g*(hse + S_g)^ese
    }
    cap_c <- pmin(cap_extra(barh), Tcap); cap_c <- pmax(cap_c, 1e-6)
    hse_c <- vsolve1d(g_se_c, rep(1e-6, n), cap_c)
    # Unconstrained workers: Newton on (h_w1, h_se)
    F_wse <- function(x1, x2) {
      C <- (w1*x1) + (rho_g*x2) * Y
      Cms <- C^(-s)
      EmuW  <- as.vector(Cms %*% gwn)   # E[c^-sigma]
      EmuSE <- as.vector((Cms * Y) %*% gwn)   # E[Y c^-sigma]
      list(F1 = w1*EmuW - a*x1^ew1, F2 = rho_g*EmuSE - a*coef_g*(x2 + S_g)^ese)
    }
    cap_fun <- function(x1) pmin(cap_extra(x1), pmax(Tcap - x1, 1e-6))
    wse_i1 <- init1; wse_i2 <- pmin(pmax((Tcap-init1)/2, 1e-6), cap_fun(init1))
    if (!is.null(warm1)) { wse_i1 <- pmin(pmax(warm1, uh), Tcap - uh)
                           wse_i2 <- pmin(pmax(warm2, 0), cap_fun(wse_i1)) }
    sol <- vsolve2d(F_wse, wse_i1, wse_i2, uh, Tcap - uh, 0, cap_fun)
    iF <- F_wse(sol$x1, sol$x2); inorm <- sqrt(iF$F1^2 + iF$F2^2)
    interior_ok <- sol$conv & is.finite(inorm) & inorm < 1e-6 &
                   sol$x1 > uh & sol$x2 > 0 & (sol$x1 + sol$x2) < (Tcap - uh)
    # Corner on the time budget: h_w1 = alpha T, h_se = (1 - alpha) T, within the cap
    g_cor <- function(al){ C <- (w1*al*Tcap) + (rho_g*(1-al)*Tcap)*Y
      as.vector(((w1 - rho_g*Y)*C^(-s)) %*% gwn) - a*(al*Tcap)^ew1 +
        a*coef_g*((1-al)*Tcap + S_g)^ese }
    al <- vsolve1d(g_cor, rep(uh/Tcap, n), rep(1 - uh/Tcap, n))
    hw1_cor <- al*Tcap; hse_cor <- pmin((1-al)*Tcap, cap_fun(hw1_cor))
    hw1 <- ifelse(cons, barh, ifelse(interior_ok, sol$x1, hw1_cor))
    hse <- ifelse(cons, hse_c, ifelse(interior_ok, sol$x2, hse_cor))
    is_corner <- !cons & !interior_ok
    # Expected utility by Gauss-Hermite, minus both disutilities
    C <- (w1*hw1) + (rho_g*hse) * Y
    EU <- as.vector(ifelse(C>0, C^om/om, -Inf) %*% gwn)
    V <- EU - psi_w1(hw1) - a*coef_g*(hse + S_g)^(1+ese)/(1+ese)
    V <- ifelse(is.finite(V) & is.finite(rho_g) & rho_g > 0, V, -Inf)   # infeasible branch
    list(V = V, hw1 = hw1, hse = hse, corner = is_corner, nx1 = sol$x1, nx2 = sol$x2)
  }
  br_m <- solve_wse_branch((1+tau)*pre$rho_m_WSE, SL, function(hbar) pmin(ifelse(is.na(barM),Tcap,barM), Tcap) - 0,
                           warm1 = warm$wsem1, warm2 = warm$wsem2)
  br_r <- solve_wse_branch(pre$rho_r_WSE,         SH, function(hbar) rep(Tcap, n),
                           warm1 = warm$wser1, warm2 = warm$wser2)
  regime_WSE <- ifelse(br_m$V > br_r$V, "micro", "reel")
  V_WSE  <- pmax(br_m$V, br_r$V) - gMH   # fixed cost of two jobs, same in both regimes
  h_w1_WSE <- ifelse(br_m$V > br_r$V, br_m$hw1, br_r$hw1)
  h_se_WSE <- ifelse(br_m$V > br_r$V, br_m$hse, br_r$hse)
  regime_WSE_solver <- ifelse(br_m$V > br_r$V,
                              ifelse(br_m$corner, "corner", "interior"),
                              ifelse(br_r$corner, "corner", "interior"))
  conv_wse <- is.finite(V_WSE)

  # ======= Logit probabilities over the four states =======
  # Computed with the log-sum-exp trick to avoid overflow. The logit scale lambda_L
  # is applied afterwards (rescaleP in est_common.R).
  Vmat <- cbind(V_W, V_WW, V_WSE, V_SE)
  vmax <- apply(Vmat, 1, max)
  logZ <- vmax + log(rowSums(exp(Vmat - vmax)))
  P <- exp(Vmat - logZ)

  list(out = data.frame(
        individual_id = dat$individual_id, draw_id = dat$draw_id,
        V_W = V_W, V_WW = V_WW, V_WSE = V_WSE, V_SE = V_SE,
        P_W = P[,1], P_WW = P[,2], P_WSE = P[,3], P_SE = P[,4],
        h_w1_in_W = h_w1_W, h_w1_in_WW = h_w1_WW, h_w2_in_WW = h_w2_WW,
        h_w1_in_WSE = h_w1_WSE, h_se_in_WSE = h_se_WSE, h_se_in_SE = h_se_SE,
        regime_model_SE = regime_SE, regime_model_WSE = regime_WSE,
        regime_WW_solver = regime_WW_solver, regime_WSE_solver = regime_WSE_solver,
        stringsAsFactors = FALSE),
       a = a, fail_ww = mean(!conv_ww), fail_wse = mean(!conv_wse),
       corner_ww = mean(regime_WW_solver == "corner"),
       corner_wse = mean(regime_WSE_solver == "corner"),
       # Newton solutions, to warm-start the next call
       warm_next = list(ww1 = sol_ww$x1, ww2 = sol_ww$x2,
                        wsem1 = br_m$nx1, wsem2 = br_m$nx2,
                        wser1 = br_r$nx1, wser2 = br_r$nx2))
}

# ======= Parallel wrapper ===========================================================
# Rows are independent, so they are split across cores and put back in order.
# Falls back to one core for small samples or if a fork fails.
solve_inner_par <- function(theta, dat, ext, pre = NULL, warm = NULL,
                            ncores = getOption("solver_ncores", parallel::detectCores())) {
  if (is.null(pre)) pre <- precompute_inner(dat, ext)
  n <- nrow(dat)
  if (ncores <= 1 || n < 4000) return(solve_inner(theta, dat, ext, pre = pre, warm = warm))
  sub_warm <- function(w, ii) if (is.null(w)) NULL else lapply(w, function(v) v[ii])
  idx <- split(seq_len(n), cut(seq_len(n), ncores, labels = FALSE))
  parts <- parallel::mclapply(idx, function(ii)
    solve_inner(theta, dat[ii, , drop = FALSE], ext, pre = subset_pre(pre, ii), warm = sub_warm(warm, ii)),
    mc.cores = ncores, mc.preschedule = TRUE)
  bad <- vapply(parts, function(p) is.null(p) || inherits(p, "try-error") || !is.list(p), logical(1))
  if (any(bad)) return(solve_inner(theta, dat, ext, pre = pre, warm = warm))   # fallback to one core
  out <- do.call(rbind, lapply(parts, `[[`, "out"))   # keeps row order
  wn <- names(parts[[1]]$warm_next)
  warm_next <- setNames(lapply(wn, function(nm)
    unlist(lapply(parts, function(p) p$warm_next[[nm]]), use.names = FALSE)), wn)
  list(out = out, a = parts[[1]]$a,
       fail_ww    = mean(!is.finite(out$V_WW)),
       fail_wse   = mean(!is.finite(out$V_WSE)),
       corner_ww  = mean(out$regime_WW_solver == "corner"),
       corner_wse = mean(out$regime_WSE_solver == "corner"),
       warm_next  = warm_next)
}

# ======= Self-test (runs only when the file is executed directly) ==================
# Solves 5,000 workers at a test theta and checks probabilities, hours and caps
if (sys.nframe() == 0) {
  data_dir <- file.path(STRUCT_DIR, "Data")
  draws <- read_parquet(file.path(data_dir, "draws_4state.parquet"))
  calib <- read_json(file.path(data_dir, "calib_scalars_4state.json"))$calib
  s2y   <- as.numeric(read_json(file.path(data_dir, "ability_params.json"))$scalars$sigma_y_sq)
  sc0   <- readRDS(file.path(data_dir, "step0_scalars_4state.rds"))
  sigma <- as.numeric(calib$sigma)
  gh <- statmod::gauss.quad(9, "hermite")
  ext <- list(sigma = sigma, eta_w_1 = as.numeric(calib$eta_w_1), sigma_y_sq = s2y,
              T = sc0$T, underline_h = sc0$h_underline, a = as.numeric(calib$a),
              gh_z = gh$nodes, gh_w = gh$weights)
  cat(sprintf("ext: sigma=%.2f eta_w_1=%.3f sigma_y_sq=%.3f T=%.0f underline_h=%.0f a=%.4g\n",
              ext$sigma, ext$eta_w_1, ext$sigma_y_sq, ext$T, ext$underline_h, ext$a))

  # Test parameter values (delta_SE = 0 means no selection shift)
  theta <- list(gamma=1.0, gamma_MH=0.3, phi=0.7, eta_w_2=1.5, eta_se=2.0,
                S_L=200, S_H=500, tau=0.10, delta_SE=0)
  cat("theta: "); print(unlist(theta))

  # 5,000 workers with all their draws
  set.seed(1)
  ids <- sample(unique(draws$individual_id), min(5000, dplyr::n_distinct(draws$individual_id)))
  dat <- draws |> filter(individual_id %in% ids)
  cat(sprintf("sample: %s workers, %s (worker,draw) rows\n",
              format(length(ids), big.mark=","), format(nrow(dat), big.mark=",")))

  # Time one solve on a single core
  pre <- precompute_inner(dat, ext)
  t0 <- proc.time()[3]
  res <- solve_inner(theta, dat, ext, pre = pre); o <- res$out
  t_ser <- proc.time()[3] - t0
  cat(sprintf("solve_inner (serial, pre): %.1fs ; WW -Inf %.2f%% (corner %.1f%%) ; WSE -Inf %.2f%% (corner %.1f%%)\n",
              t_ser, 100*res$fail_ww, 100*res$corner_ww, 100*res$fail_wse, 100*res$corner_wse))

  # The parallel solve must give the same answer
  t0 <- proc.time()[3]
  resp <- solve_inner_par(theta, dat, ext, pre = pre); op <- resp$out
  t_par <- proc.time()[3] - t0
  num <- c("V_W","V_WW","V_WSE","V_SE","P_W","P_WW","P_WSE","P_SE",
           "h_w1_in_W","h_w2_in_WW","h_se_in_SE","h_se_in_WSE")
  maxdiff <- max(vapply(num, function(c)
    max(abs(ifelse(is.finite(o[[c]]), o[[c]], 0) - ifelse(is.finite(op[[c]]), op[[c]], 0))), numeric(1)))
  cat(sprintf("solve_inner_par (%d cores): %.1fs  -> speedup x%.2f vs serial ; max|serial-parallel|=%.3g\n",
              getOption("solver_ncores", parallel::detectCores()), t_par, t_ser/t_par, maxdiff))
  stopifnot("CHK(par) parallel == serial" = maxdiff < 1e-8)

  # A warm-started solve at the same theta must also give the same answer
  t0 <- proc.time()[3]
  resw <- solve_inner_par(theta, dat, ext, pre = pre, warm = resp$warm_next); ow <- resw$out
  t_warm <- proc.time()[3] - t0
  wd <- max(vapply(num, function(c)
    max(abs(ifelse(is.finite(o[[c]]),o[[c]],0) - ifelse(is.finite(ow[[c]]),ow[[c]],0))), numeric(1)))
  cat(sprintf("solve_inner_par (warm): %.1fs  -> x%.2f vs cold-parallel ; max|cold-warm|=%.3g\n",
              t_warm, t_par/t_warm, wd))
  stopifnot("CHK(warm) warm == cold" = wd < 1e-6)

  # Sanity checks
  psum <- o$P_W + o$P_WW + o$P_WSE + o$P_SE
  stopifnot("CHK(a) prob sum (4 states)" = all(abs(psum - 1) < 1e-8))
  finiteV <- with(o, is.finite(V_W) & is.finite(V_SE) &
                     (is.finite(V_WW)|V_WW==-Inf) & (is.finite(V_WSE)|V_WSE==-Inf))
  stopifnot("CHK(b) V finite/-Inf" = all(finiteV) & !any(is.nan(unlist(o[c("V_W","V_WW","V_WSE","V_SE")]))))
  stopifnot("CHK(c) h>=0 finite" = all(o$h_w1_in_W>=0, o$h_w2_in_WW>=0, o$h_se_in_SE>=0,
                                       o$h_se_in_WSE>=0, na.rm=TRUE) &
                                   all(is.finite(c(o$h_w1_in_W,o$h_se_in_SE,o$h_se_in_WSE))))
  se_rows <- dat$model_state=="SE" & !is.na(dat$bar_m)
  stopifnot("CHK(d) SE micro h_se<=bar_m" =
    all(o$regime_model_SE[se_rows]!="micro" | o$h_se_in_SE[se_rows] <= dat$bar_m[se_rows] + 1e-6))
  stopifnot("CHK(e) SE reel h_se<=T" =
    all(o$regime_model_SE[dat$model_state=="SE"]!="reel" | o$h_se_in_SE[dat$model_state=="SE"] <= ext$T + 1e-6))
  cat(sprintf("[CHK] (a) prob-sum=1 (4 states)  (b) V finite  (c) h>=0  (d) SE micro<=bar_m  (e) SE reel<=T  ALL PASS\n"))
  cat(sprintf("       external a = %.4g (from calib_scalars_4state.json)\n", res$a))

  cat("\nMean choice probabilities:\n")
  print(round(colMeans(o[,c("P_W","P_WW","P_WSE","P_SE")]), 4))
  cat("\nMedian hours (where state relevant):\n")
  cat(sprintf("  h_w1(W)=%.0f  h_w2(WW)=%.0f  h_se(SE)=%.0f  h_se(WSE)=%.0f\n",
      median(o$h_w1_in_W), median(o$h_w2_in_WW), median(o$h_se_in_SE), median(o$h_se_in_WSE)))
  cat("\nSE / WSE regime split (micro vs reel):\n")
  print(table(o$regime_model_SE)); print(table(o$regime_model_WSE))
  cat("\nStep 6 self-test complete.\n")
}
