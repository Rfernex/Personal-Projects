# ==== Structural Estimation — Step 7: two-step GMM (Hansen 1982) ==============
# Estimates theta = (gamma, gamma_MH, phi, eta_w_2, eta_se, S_L, S_H, tau, b)
# over 11 moments (2 over-identifying). Calls the Step-6 inner solver at every
# theta. First stage (identity W) -> bootstrap optimal W_hat -> second stage ->
# inference (sandwich + block-bootstrap SE) -> J-test -> identification. Output:
# theta_hat.json.
#
# COMPUTE NOTE. Each solve_inner is ~1 min/1.25M rows. The full spec (30 Sobol
# starts + L-BFGS refine + B=500 bootstrap REFITS x10 starts) is ~10^5-10^6
# solver calls — infeasible in pure R; it needs an Rcpp port of solve_inner and
# cluster parallelisation. This script runs a SMOKE config by default (set
# SMOKE <- FALSE for production) to validate the full machinery end to end.
# =============================================================================

if (!require("pacman")) install.packages("pacman")
pacman::p_load(arrow, dplyr, jsonlite, statmod, randtoolbox)   # MASS::ginv used via namespace (not attached, to avoid masking dplyr::select)

structural_dir <- "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Structural_Estimation_tIR010"
data_dir <- file.path(structural_dir, "Data")
source(file.path(structural_dir, "step6_inner_solver.R"))   # defines solve_inner, vsolve*

# Run configuration, set via the GMM_CONFIG environment variable (default check):
#   check : tiny, just verifies the code runs (throwaway numbers)
#   real  : moderate sample, full two-step + sandwich SE, sized for ~overnight
#   full  : the complete specification (infeasible in pure R; needs a fast solver)
run_cfg <- Sys.getenv("GMM_CONFIG", "check")
# PATCH 3 (revised): multistart fitted to the 6h watchdog; no L-BFGS, no CMA-ES.
cfg <- switch(run_cfg,
  check = list(n_workers=500,  K1=3,  K2=2, maxit=15,  reltol=1e-3, lbfgs=FALSE, B_W=100, B_SE=0,   n_perturb=1),
  real  = list(n_workers=3000, K1=16, K2=3, maxit=200, reltol=1e-4, lbfgs=FALSE, B_W=500, B_SE=0,   n_perturb=2),
  full  = list(n_workers=Inf,  K1=30, K2=5, maxit=400, reltol=1e-5, lbfgs=FALSE, B_W=500, B_SE=500, n_perturb=5),
  stop("unknown GMM_CONFIG (use check / real / full)"))
cat(sprintf("========================================\nStep 7: two-step GMM  [config = %s]\nstart: %s\n========================================\n\n",
            run_cfg, format(Sys.time(), "%Y-%m-%d %H:%M:%S")))

# Live progress tracker: counts every objective evaluation, prints a heartbeat
# (timestamp, stage, eval count, elapsed minutes, best objective) every 20 evals.
PROG <- new.env(); PROG$n <- 0L; PROG$t0 <- as.numeric(Sys.time()); PROG$best <- Inf; PROG$stage <- "init"
tick <- function(val) {
  PROG$n <- PROG$n + 1L
  if (is.finite(val) && val < PROG$best) PROG$best <- val
  if (PROG$n %% 20L == 0L)
    cat(sprintf("    [%s] stage=%s  eval=%d  elapsed=%.1f min  best_obj=%.5g\n",
        format(Sys.time(), "%H:%M:%S"), PROG$stage, PROG$n,
        (as.numeric(Sys.time()) - PROG$t0)/60, PROG$best))
  flush.console()
}

# ── Load inputs (PATCH 7: 4-state) ───────────────────────────────────────────────
panel <- read_parquet(file.path(data_dir, "panel_step2_v6.parquet"))
draws <- read_parquet(file.path(data_dir, "draws_4state_v2.parquet"))   # PATCH 1.7: Heckman-corrected W2
calib <- read_json(file.path(data_dir, "calib_scalars_4state.json"))$calib
s2y   <- as.numeric(read_json(file.path(data_dir, "ability_params.json"))$scalars$sigma_y_sq)
sc0   <- readRDS(file.path(data_dir, "step0_scalars_4state.rds"))
sigma <- as.numeric(calib$sigma); gh <- statmod::gauss.quad(9, "hermite")

# Worker-level frame (one row/worker) for data moments + extri/constrained join.
# log_aSE_obs (PIECE 1.3): the worker's log entrepreneurial ability; for observed SE
# workers this is their observed log y_SE (pinned in Step 5), used for the m11 data target.
ase_obs <- draws |> group_by(individual_id) |> summarise(log_aSE_obs=first(log_aSE), .groups="drop")
wkr <- panel |> group_by(individual_id) |> arrange(date, .by_group=TRUE) |>
  summarise(model_state=as.character(first(model_state)), regime_sub=as.character(first(regime_sub)),
            constrained=first(constrained), extri=first(extri),
            h_pri=first(h_pri_ann_mean), h_sec=first(h_sec_ann_mean), .groups="drop") |>
  left_join(draws |> distinct(individual_id, abatement_class), by="individual_id") |>
  left_join(ase_obs, by="individual_id")

# ── 7.1 external scalars (PATCH 6.1: a calibrated externally in Step 1+2) ────────
a_ext <- as.numeric(calib$a)
ext <- list(sigma=sigma, eta_w_1=as.numeric(calib$eta_w_1), sigma_y_sq=s2y, T=sc0$T,
            underline_h=sc0$h_underline, a=a_ext, gh_z=gh$nodes, gh_w=gh$weights)
cat(sprintf("[7.1] external: a=%.4g  eta_w_1=%.3f  T=%.0f  underline_h=%.0f  (w_1_P50=%.3f h_med_P50=%.0f)\n",
            a_ext, ext$eta_w_1, ext$T, ext$underline_h, as.numeric(calib$w_1_P50), as.numeric(calib$h_med_P50)))

# ── Moment helpers ──────────────────────────────────────────────────────────────
wmean <- function(x,w){ ok<-is.finite(x)&is.finite(w)&w>0; sum(x[ok]*w[ok])/sum(w[ok]) }
wvar  <- function(x,w){ ok<-is.finite(x)&is.finite(w)&w>0; m<-wmean(x[ok],w[ok]); sum(w[ok]*(x[ok]-m)^2)/sum(w[ok]) }

# 11 DATA moments on a worker-level frame d. m11 = mean log entrepreneurial
# earnings among observed SE workers (PIECE 1.3 convention: mean of log y).
data_moments <- function(d) {
  W <- sum(d$extri)
  sh <- function(mask) sum(d$extri[mask])/W
  se <- d$model_state=="SE"; dual <- d$model_state %in% c("WW","WSE")
  m1 <- sh(se); m2 <- sh(dual); m3 <- sh(d$model_state=="WSE")/m2
  cww <- d$model_state=="WW" & !is.na(d$constrained) & d$constrained==1
  m4 <- wvar(log(d$h_sec[cww]), d$extri[cww])
  m5 <- wvar(log(d$h_pri[se]), d$extri[se])
  mic <- se & d$regime_sub=="micro"; ree <- se & d$regime_sub=="reel"
  m6 <- wmean(log(d$h_pri[mic]), d$extri[mic]); m7 <- wmean(log(d$h_pri[ree]), d$extri[ree])
  msec <- function(k){ sk <- se & !is.na(d$abatement_class) & d$abatement_class==k
    den <- sum(d$extri[sk]); if (!is.finite(den) || den==0) return(NA_real_)
    sum(d$extri[sk & d$regime_sub=="micro"], na.rm=TRUE)/den }
  m8 <- msec(1); m9 <- msec(2); m10 <- msec(3)
  m11 <- wmean(d$log_aSE_obs[se], d$extri[se])     # mean log y_SE among observed SE
  c(m1,m2,m3,m4,m5,m6,m7,m8,m9,m10,m11)
}

# 11 MODEL moments. SHARE moments (m1-m3) UNREWEIGHTED (prior draws, uniform 1/R) ---
# this is the scope boundary; Piece-2 posterior weights are NOT applied to them.
# CONDITIONAL moments (m4-m10) use the Piece-2 posterior weight wt (P_observed-state,
# self-normalized per worker), over observed-state workers. m11 is model-choice-weighted.
# Returns the 11 moments; the ESS of the posterior weights is returned via attr().
model_moments <- function(o, meta, delta_SE) {
  w <- meta$extri; ms <- as.character(meta$model_state)
  R <- length(unique(meta$draw_id))
  Wtot <- sum(tapply(w, meta$individual_id, function(z) z[1]))
  # --- SHARE moments: SCOPE BOUNDARY -- unconditional prior draws, uniform 1/R, NO wt ---
  sh <- function(P) sum(w * P) / (R * Wtot)
  m1 <- sh(o$P_SE); m2 <- sh(o$P_WW)+sh(o$P_WSE); m3 <- sh(o$P_WSE)/m2
  # --- Piece 2 posterior weights: P(observed state) self-normalized within worker ---
  p_obs <- ifelse(ms=="W", o$P_W, ifelse(ms=="WW", o$P_WW, ifelse(ms=="WSE", o$P_WSE, o$P_SE)))
  denom <- ave(p_obs, meta$individual_id, FUN=sum)
  wt <- ifelse(is.finite(denom) & denom>0, p_obs/denom, 1/R)   # self-normalized; sum_r wt = 1
  cwmean <- function(x,mask){ ww<-(w*wt)[mask]; xx<-x[mask]; ok<-is.finite(xx)&is.finite(ww)&ww>0
    if(!sum(ok)) return(NA_real_); sum(xx[ok]*ww[ok])/sum(ww[ok]) }
  cwvar  <- function(x,mask){ ww<-(w*wt)[mask]; xx<-x[mask]; ok<-is.finite(xx)&is.finite(ww)&ww>0
    if(!sum(ok)) return(NA_real_); m<-sum(xx[ok]*ww[ok])/sum(ww[ok]); sum(ww[ok]*(xx[ok]-m)^2)/sum(ww[ok]) }
  cww <- ms=="WW" & !is.na(meta$constrained) & meta$constrained==1
  se  <- ms=="SE"
  m4 <- cwvar(log(o$h_w2_in_WW), cww)               # over observed constrained WW
  m5 <- cwvar(log(o$h_se_in_SE), se)                # over observed SE
  mic <- se & o$regime_model_SE=="micro"; ree <- se & o$regime_model_SE=="reel"
  m6 <- cwmean(log(o$h_se_in_SE), mic); m7 <- cwmean(log(o$h_se_in_SE), ree)
  msec <- function(k){ sk <- se & !is.na(meta$abatement_class) & meta$abatement_class==k
    den <- sum((w*wt)[sk], na.rm=TRUE); if (!is.finite(den)||den==0) return(NA_real_)
    sum((w*wt)[sk & o$regime_model_SE=="micro"], na.rm=TRUE)/den }
  m8 <- msec(1); m9 <- msec(2); m10 <- msec(3)
  # --- m11: model-choice-weighted mean log entrepreneurial earnings (NOT Piece-2 wt) ---
  logy <- meta$log_aSE + delta_SE
  m11 <- sum(w * o$P_SE * logy, na.rm=TRUE) / sum(w * o$P_SE, na.rm=TRUE)
  mm <- c(m1,m2,m3,m4,m5,m6,m7,m8,m9,m10,m11)
  # ESS of posterior weights among conditional-moment workers (Piece 2.3 diagnostic)
  condset <- se | cww
  ess <- tapply((wt[condset]), meta$individual_id[condset], function(z){ z<-z/sum(z); 1/sum(z^2) })
  attr(mm, "ess_median") <- median(ess, na.rm=TRUE)
  mm
}

m_data <- data_moments(wkr)
cat("[7.1] 11 data moments (m11 = mean log y_SE among observed SE):\n"); print(round(m_data, 4))

# ── Draws subsample for the inner solver (CRN preserved within the subsample) ────
set.seed(20260514)
all_ids <- unique(draws$individual_id)
ids <- if (is.finite(cfg$n_workers)) sample(all_ids, min(cfg$n_workers, length(all_ids))) else all_ids
dat <- draws |> filter(individual_id %in% ids)
meta <- dat |> left_join(wkr |> select(individual_id, extri), by="individual_id")
cat(sprintf("[7.2] solver sample: %s workers, %s rows\n", format(length(ids),big.mark=","), format(nrow(dat),big.mark=",")))

# Wire in the solver speedups (Steps 6 levers 2/4/6): precompute the theta-independent
# quantities for the main sample ONCE, and carry warm-start state across evaluations.
PRE  <- precompute_inner(dat, ext)
WARM <- new.env(); WARM$state <- NULL

# ── Parameter bounds + (un)pack ─────────────────────────────────────────────────
pnames <- c("gamma","gamma_MH","phi","eta_w_2","eta_se","S_L","S_H","tau","delta_SE")  # PIECE 1.1: +delta_SE
lo <- c(0.2,0.0, 0.1,0.05,0.5,0,  50, 0.0, -2.0)
hi <- c(2.0,12.0,1.0,5.0, 3.5,200,600,1.0,  0.5)  # RESPEC: gamma_MH now an ADDITIVE dual-job fixed cost (utils, ~Lale 3-5);
                                                  # bound widened 1.0 -> 12.0. delta_SE asymmetric (SE-MLE upward-biased)
as_theta <- function(v) setNames(as.list(v), pnames)

# GMM objective (returns Inf on infeasible a or non-finite moments). dat_/meta_/
# mdata_ default to the main sample but can be swapped for bootstrap resamples;
# pre_ is the matching precompute and warm_env carries Newton warm-starts (NULL for
# bootstrap resamples, whose rows do not align with the main sample).
gmm_obj <- function(v, Wm, dat_=dat, meta_=meta, mdata_=m_data, pre_=PRE, warm_env=WARM) {
  th <- as_theta(v)
  if (th$S_H <= th$S_L + 50 || any(v < lo) || any(v > hi)) { tick(1e12); return(1e12) }
  ws  <- if (!is.null(warm_env)) warm_env$state else NULL
  res <- tryCatch(solve_inner_par(th, dat_, ext, pre=pre_, warm=ws), error=function(e) NULL)
  if (is.null(res)) { tick(1e12); return(1e12) }
  if (!is.null(warm_env)) warm_env$state <- res$warm_next
  mm <- model_moments(res$out, meta_, th$delta_SE)
  g <- as.numeric(mm) - mdata_
  g[!is.finite(g)] <- 0    # thin-subsample sector moments may be NA -> non-contributing, not a reject
  val <- as.numeric(t(g) %*% Wm %*% g); tick(val); val
}

# ── 7.2 first stage (identity W), Sobol multistart (PATCH 7.3: 8 dims, no b) ─────
Wm_I <- diag(11)                                     # 11 moments (stage 1 uses W_diag below)
sob <- randtoolbox::sobol(cfg$K1, dim=9, scrambling=1, seed=20260514)   # PIECE 1.1: 9 dims
starts <- t(apply(sob, 1, function(u){
  v <- lo + u*(hi-lo)
  v[7] <- max(v[7], v[6] + 50)                       # S_H > S_L + 50
  v[9] <- max(-2.0, min(0.5, -0.5 + (u[9]-0.5)*3.0)) # delta_SE: Sobol centered at -0.5
  v }))
# CHECKPOINT (b): a is now externally calibrated (PATCH 6.1); just confirm positive.
bad_starts <- integer(0)
if (a_ext > 0 && is.finite(a_ext)) {
  cat(sprintf("[CHK b] external a = %.4g (> 0, finite) — applies to all starts.\n", a_ext))
} else { bad_starts <- 1L; cat("[CHK b] FAIL: external a not positive/finite.\n") }

# ── 7.1c bootstrap weight matrix FIRST (PATCH 2: feeds the diagonal stage-1 W) ──
cat(sprintf("[7.1c] bootstrap weight matrix (B=%d data-moment resamples)...\n", cfg$B_W))
uid <- unique(wkr$individual_id)
boot_dm <- t(sapply(seq_len(cfg$B_W), function(b){
  set.seed(1000+b); rs <- sample(uid, length(uid), replace=TRUE)
  data_moments(wkr[match(rs, wkr$individual_id),]) }))
S_hat <- cov(boot_dm, use="pairwise.complete.obs")
cn <- kappa(S_hat)
if (cn > 1e8) { S_hat <- S_hat + 1e-4*diag(diag(S_hat)); cat(sprintf("   S_hat cond=%.2g -> regularised.\n", cn)) }
W_hat <- solve(S_hat)                                  # stage-2 optimal weight (unchanged)
# PATCH 2.1: diagonal stage-1 weight = inverse bootstrap variances of the data moments.
s_diag <- diag(S_hat); mom_se_boot <- sqrt(pmax(s_diag, 0))
if (any(s_diag <= 0)) stop("[CHK 2a] HALT — non-positive bootstrap variance: ", paste(which(s_diag<=0), collapse=","))
W_diag <- diag(1 / s_diag)
spread <- max(diag(W_diag)) / min(diag(W_diag))
condWd <- max(diag(W_diag)) / min(diag(W_diag))
cat("[7.1c] bootstrap SE of the 10 data moments:\n  "); cat(sprintf("%.4g ", mom_se_boot)); cat("\n")
cat("[7.1c] diagonal stage-1 weights 1/SE^2:\n  "); cat(sprintf("%.4g ", diag(W_diag))); cat("\n")
cat(sprintf("[7.1c] moment-scale spread (max/min weight) = %.4g  (was 1 under identity)\n", spread))
if (condWd > 1e8) cat(sprintf("[CHK 2b] NOTE cond(W_diag)=%.2g > 1e8 (extreme moment-scale spread).\n", condWd))
cat(sprintf("[7.1c] cond(S_hat)=%.3g\n", kappa(S_hat)))

# ── 7.2 first stage with the DIAGONAL weight (PATCH 2.2) + aggressive multistart (PATCH 3) ──
cat(sprintf("[7.2] %d Sobol starts; Nelder-Mead maxit=%d, diagonal stage-1 weight...\n", cfg$K1, cfg$maxit))
PROG$stage <- "stage1"
fit1 <- lapply(seq_len(nrow(starts)), function(k){
  o <- optim(starts[k,], gmm_obj, Wm=W_diag, method="Nelder-Mead",
             control=list(maxit=cfg$maxit, reltol=cfg$reltol))
  cat(sprintf("   start %2d: obj=%.5g  theta=[%s]\n", k, o$value,
              paste(sprintf("%.3f", o$par), collapse=" "))); o })
obj1 <- sapply(fit1, function(o) o$value)
ord <- order(obj1); top <- ord[seq_len(min(cfg$K2, length(ord)))]
# PATCH 3 diagnostic: dispersion of the multistart objectives (clustered = dominant basin)
cat(sprintf("[7.2] start-objective distribution: min=%.5g median=%.5g max=%.5g (spread=%.3g)\n",
            min(obj1), median(obj1), max(obj1), max(obj1)/max(min(obj1),1e-12)))
# PATCH 3.2/3.3: NO L-BFGS polish, NO CMA-ES (numerical gradients thrash on this surface).
best1 <- top[which.min(sapply(top, function(k) fit1[[k]]$value))]
theta1 <- fit1[[best1]]$par
cat(sprintf("[7.2] top-%d theta (param x rank):\n", length(top)))
print(round(sapply(top, function(k) fit1[[k]]$par), 4))
# Identity-weighted sum of squares at theta1 (comparable to the previous run's ~5.1)
g1 <- as.numeric(model_moments(solve_inner_par(as_theta(theta1), dat, ext, pre=PRE)$out, meta, as_theta(theta1)$delta_SE)) - m_data
ssq1 <- sum(g1^2, na.rm=TRUE)
cat(sprintf("[7.2] theta_hat_1: stage1-obj(W_diag)=%.5g ; identity SSQ=%.4g (prev run approx 5.1)\n",
            fit1[[best1]]$value, ssq1))

# ── 7.4 second stage (optimal W) ────────────────────────────────────────────────
cat("[7.4] second-stage GMM (optimal W)...\n")
PROG$stage <- "stage2"
maxit2 <- as.integer(cfg$maxit * 0.75)          # perturbed restarts: 3/4 budget (150 for real)
o2 <- optim(theta1, gmm_obj, Wm=W_hat, method="Nelder-Mead", control=list(maxit=cfg$maxit, reltol=cfg$reltol))
perturb <- lapply(seq_len(cfg$n_perturb), function(j){ set.seed(2000+j)
  optim(theta1*(1+runif(9,-0.1,0.1)), gmm_obj, Wm=W_hat, method="Nelder-Mead",
        control=list(maxit=maxit2, reltol=cfg$reltol)) })
cand <- c(list(o2), perturb); theta_hat <- cand[[which.min(sapply(cand,function(o)o$value))]]$par
obj_hat <- min(sapply(cand, function(o) o$value))
cat(sprintf("[7.4] theta_hat obj=%.4g\n", obj_hat))
th_hat <- as_theta(theta_hat)
res_hat <- solve_inner_par(th_hat, dat, ext, pre=PRE, warm=WARM$state)
mm_hat <- model_moments(res_hat$out, meta, th_hat$delta_SE); ess_med <- attr(mm_hat, "ess_median"); mm_hat <- as.numeric(mm_hat)
a_hat <- res_hat$a
cat(sprintf("[7.4] corner WW share=%.1f%%  WSE=%.1f%%  a_hat=%.4g\n",
            100*res_hat$corner_ww, 100*res_hat$corner_wse, a_hat))

# ── 7.5 inference: numerical Jacobian + sandwich SE ─────────────────────────────
Nw <- sum(wkr$extri)
PROG$stage <- "jacobian"
Gjac <- sapply(seq_along(theta_hat), function(j){
  h <- 1e-4*max(abs(theta_hat[j]),1); vp<-theta_hat; vm<-theta_hat; vp[j]<-vp[j]+h; vm[j]<-vm[j]-h
  rp <- solve_inner_par(as_theta(vp),dat,ext,pre=PRE,warm=WARM$state)
  rm_ <- solve_inner_par(as_theta(vm),dat,ext,pre=PRE,warm=WARM$state)
  (as.numeric(model_moments(rp$out,meta,as_theta(vp)$delta_SE)) -
   as.numeric(model_moments(rm_$out,meta,as_theta(vm)$delta_SE)))/(2*h) })   # 11 x 9
Gjac[!is.finite(Gjac)] <- 0    # thin-cell NA derivative -> moment locally insensitive
GtWG <- t(Gjac) %*% W_hat %*% Gjac
rc <- rcond(GtWG)                                  # reciprocal condition number
se_singular <- rc < 1e-12
if (se_singular) {
  cat(sprintf("[7.5] G'WG near-singular (rcond=%.2e) -> Moore-Penrose pseudo-inverse; SEs unreliable for weak directions.\n", rc))
  bread <- MASS::ginv(GtWG)
} else bread <- solve(GtWG)
V_sand <- bread %*% t(Gjac) %*% W_hat %*% S_hat %*% W_hat %*% Gjac %*% bread / Nw
se_sand <- sqrt(pmax(diag(V_sand), 0))
names(se_sand) <- pnames

# 7.5.3 block-bootstrap SE: resample workers (individual_id) with replacement,
# refit a reduced GMM (10 Sobol starts, Nelder-Mead) per resample. PRODUCTION
# ONLY (B_SE=0 in SMOKE) — this is the dominant compute cost.
np <- length(pnames)   # 9 parameters
se_boot <- setNames(rep(NA_real_, np), pnames)
if (cfg$B_SE > 0) {
  cat(sprintf("[7.5] block-bootstrap SE (B=%d refits x 10 starts)...\n", cfg$B_SE))
  PROG$stage <- "bootstrapSE"
  sob_b <- randtoolbox::sobol(10, dim=np, seed=999)
  draws_by_id <- split(seq_len(nrow(dat)), dat$individual_id)   # row indices per worker
  bse <- matrix(NA_real_, cfg$B_SE, np); nok <- 0
  for (bb in seq_len(cfg$B_SE)) {
    ok <- tryCatch({
      set.seed(3000+bb); rs <- sample(ids, length(ids), replace=TRUE)
      idx <- unlist(draws_by_id[as.character(rs)], use.names=FALSE)
      datb <- dat[idx,]; metab <- meta[idx,]; preb <- precompute_inner(datb, ext)
      mdb  <- data_moments(wkr[match(rs, wkr$individual_id),])
      stb <- t(apply(sob_b, 1, function(u){ v<-lo+u*(hi-lo); v[7]<-max(v[7],v[6]+50)
                                            v[9]<-max(-2.0,min(0.5,-0.5+(u[9]-0.5)*3.0)); v }))
      fb <- lapply(seq_len(nrow(stb)), function(k)
        optim(stb[k,], gmm_obj, Wm=W_hat, dat_=datb, meta_=metab, mdata_=mdb, pre_=preb, warm_env=NULL,
              method="Nelder-Mead", control=list(maxit=cfg$maxit, reltol=1e-3)))
      bse[bb,] <<- fb[[which.min(sapply(fb,function(o)o$value))]]$par; nok <- nok+1; TRUE
    }, error=function(e){ cat(sprintf("   resample %d failed: %s\n", bb, conditionMessage(e))); FALSE })
  }
  se_boot <- setNames(apply(bse, 2, sd, na.rm=TRUE), pnames)
  cat(sprintf("[7.5] bootstrap SE over %d successful refits.\n", nok))
}

# ── 7.6 J-test ──────────────────────────────────────────────────────────────────
g_hat <- mm_hat - m_data; g_hat[!is.finite(g_hat)] <- 0    # thin-cell NA -> non-contributing
J <- Nw * as.numeric(t(g_hat) %*% W_hat %*% g_hat)
pval <- pchisq(J, df=2, lower.tail=FALSE)

# ── 7.7 sensitivity + moment-fit standard errors ─────────────────────────────────
sens_max <- apply(abs(Gjac), 2, max); weak <- pnames[sens_max < 1e-3]
mom_se <- sqrt(pmax(diag(S_hat), 0))             # data-moment sampling (sandwich) SE
resid  <- m_data - mm_hat                         # data - model
ci_lo  <- resid - 1.96*mom_se; ci_hi <- resid + 1.96*mom_se
poor   <- which(is.finite(resid) & is.finite(mom_se) & abs(resid) > 2*mom_se)  # |resid| > 2 SE
mlab <- c("solo SE share","dual share","WSE within dual","var log h_sec (cons WW)",
          "var log h (SE)","mean log h micro","mean log h reel","micro share sec1",
          "micro share sec2","micro share sec3","mean log y_SE (obs SE)")  # 11 moments (+m11)

# ── Corner share in V^WW, and (if elevated) which cells ──────────────────────────
corner_ww <- res_hat$corner_ww
corner_cells <- NULL
if (corner_ww > 0.05) {
  cl <- panel |> dplyr::distinct(individual_id, cell)
  oc <- res_hat$out |> dplyr::left_join(cl, by="individual_id")
  corner_cells <- oc |> dplyr::group_by(cell) |>
    dplyr::summarise(corner_share=mean(regime_WW_solver=="corner"), n=dplyr::n(), .groups="drop") |>
    dplyr::arrange(dplyr::desc(corner_share))
}

runtime_hours <- (as.numeric(Sys.time()) - PROG$t0)/3600

# ── Checkpoints (4-state task checkpoints) ───────────────────────────────────────
chk <- character(0)
# (interior) theta in interior of all bounds
at_bound <- (theta_hat <= lo + 1e-6*(hi-lo)) | (theta_hat >= hi - 1e-6*(hi-lo))
if (any(at_bound)) for (p in pnames[at_bound]) chk <- c(chk, sprintf("boundary solution likely: %s at bound", p))
if (length(bad_starts)) chk <- c(chk, "(b) external a not positive/finite")
condS <- kappa(S_hat)
if (condS > 1e8) chk <- c(chk, sprintf("(d) cond(S_hat)=%.2g > 1e8 (regularised in 7.3)", condS))
# (e) corner share in V^WW below 10%
halt_e <- corner_ww > 0.10
if (halt_e) chk <- c(chk, sprintf("(e) HALT: corner WW share %.1f%% > 10%% (something is wrong)", 100*corner_ww))
# (f) S_L and S_H identified: at least one |sensitivity| entry > 1e-3 in each column
slh_idx <- match(c("S_L","S_H"), pnames)
slh_id  <- apply(abs(Gjac[, slh_idx, drop=FALSE]), 2, max) > 1e-3
if (!all(slh_id)) chk <- c(chk, sprintf("(f) weakly identified fixed cost(s): %s",
                                         paste(c("S_L","S_H")[!slh_id], collapse=", ")))
if (se_singular) chk <- c(chk, "(SE) G'WG singular -> sandwich SEs via pseudo-inverse; unreliable for weakly-identified params")
# PATCH 3 checkpoints: (3a) stage-1 best (W_diag) objective < 1.0; (3b) top-K2 agreement.
stage1_best <- fit1[[best1]]$value
if (!(stage1_best < 1.0)) chk <- c(chk, sprintf("(3a) stage-1 best obj=%.3g not < 1.0 (identity SSQ=%.3g vs prev ~5.1)", stage1_best, ssq1))
topK_par <- sapply(top, function(k) fit1[[k]]$par); rng <- apply(topK_par, 1, function(z) diff(range(z)))
disagree <- pnames[rng > 0.5*(hi-lo)]
if (length(disagree)) chk <- c(chk, sprintf("(3b) top-%d starts disagree (multiple basins) on: %s", length(top), paste(disagree, collapse=", ")))
# (3c) runtime guard
if (runtime_hours > 5.5) chk <- c(chk, sprintf("(3c) runtime %.2fh exceeded 5.5h target", runtime_hours))
# PIECE checkpoints (a) delta_SE interior; (b) ESS>=5; (c) scope boundary (m1-m3 unreweighted).
dse <- theta_hat[match("delta_SE", pnames)]
if (dse <= lo[9] + 0.01*(hi[9]-lo[9])) chk <- c(chk, sprintf("(a) HALT: delta_SE pinned at LOWER bound (%.3f); widen bound", dse))
if (dse >= hi[9] - 0.01*(hi[9]-lo[9])) chk <- c(chk, sprintf("(a) HALT: delta_SE pinned at UPPER bound (%.3f); selection runs opposite", dse))
if (!is.finite(ess_med) || ess_med < 5) chk <- c(chk, sprintf("(b) WARNING median ESS=%.1f < 5 at theta_hat: importance reweighting starving; conditional moments noisy (raise R)", ess_med))
# (c) scope-boundary assertion: m1-m3 must equal the UNREWEIGHTED prior shares.
sh_chk <- function(P) sum(meta$extri * P)/(length(unique(meta$draw_id))*sum(tapply(meta$extri, meta$individual_id, function(z) z[1])))
m1_unrw <- sh_chk(res_hat$out$P_SE)
if (abs(m1_unrw - mm_hat[1]) > 1e-10) stop(sprintf("[CHK c] HALT: share moment m1 is reweighted (got %.6g, unreweighted %.6g) -- scope boundary violated.", mm_hat[1], m1_unrw))
cat("[CHK c] scope boundary OK: share moments m1-m3 are unreweighted prior shares.\n")

# ── FINAL REPORT ─────────────────────────────────────────────────────────────────
cat("\n\n==================== FINAL REPORT [config = ", run_cfg, "] ====================\n", sep="")
# (1) theta_hat with sandwich SE
cat("\n(1) theta_hat (point estimate +/- sandwich SE):\n")
for (i in seq_along(pnames))
  cat(sprintf("    %-9s = %12.5g   SE = %-12.5g  [%.4g, %.4g]\n",
              pnames[i], theta_hat[i], se_sand[i], lo[i], hi[i]))
# (2)+(3) moment table with CI, flag |resid|>2SE
cat("\n(2) Moment fit (data, model, residual, 95% sandwich CI on residual):\n")
cat(sprintf("    %-3s %-24s %9s %9s %9s %20s %s\n","#","moment","data","model","resid","95% CI","flag"))
for (i in 1:11) {
  flag <- if (i %in% poor) "  ** (|resid|>2SE)" else ""
  cat(sprintf("    %-3d %-24s %9.4g %9.4g %9.4g  [%8.4g,%8.4g]%s\n",
              i, mlab[i], m_data[i], mm_hat[i], resid[i], ci_lo[i], ci_hi[i], flag))
}
if (length(poor)) cat(sprintf("    -> poorly-fit moments (>2 SE): %s\n", paste(poor, collapse=", ")))
cat(sprintf("\n(1b) delta_SE = %.4f  SE = %.4g  [bounds %.2f, %.2f]  (%s)\n",
            dse, se_sand[match("delta_SE",pnames)], lo[9], hi[9],
            if (dse<=lo[9]+0.01*(hi[9]-lo[9])) "AT LOWER BOUND" else if (dse>=hi[9]-0.01*(hi[9]-lo[9])) "AT UPPER BOUND" else "interior"))
# (4) external a (fixed; no longer theta-dependent)
a_in_range <- is.finite(a_hat) && a_hat >= 1e-10 && a_hat <= 1e-6
cat(sprintf("\n(4) external disutility scale a = %.4g  [%s expected range 1e-10..1e-6]\n",
            a_hat, if (a_in_range) "IN" else "OUT OF"))
# (5) J-test
cat(sprintf("\n(5) J-statistic = %.4g   df = 2 (11 moments - 9 params)   p-value = %.4g\n", J, pval))
# (6) sensitivity matrix 9 x 11 (params x moments), scientific 2 sig figs
cat("\n(6) Sensitivity matrix dG/dtheta (rows = 9 params, cols = 11 moments):\n")
St <- t(Gjac)                                   # 9 x 11
cat(sprintf("    %-9s %s\n", "", paste(sprintf("%9s", paste0("m",1:11)), collapse="")))
for (i in seq_along(pnames))
  cat(sprintf("    %-9s %s\n", pnames[i], paste(sprintf("%9.1e", St[i,]), collapse="")))
# (7) weak identification
if (length(weak)) { cat(sprintf("\n(7) WEAKLY IDENTIFIED (max|sens| < 1e-3): %s\n", paste(weak, collapse=", ")))
} else { cat("\n(7) no weakly-identified parameters (all max|sens| >= 1e-3).\n") }
# (8) corner share
cat(sprintf("\n(8) corner share in V^WW = %.1f%% (interior %.1f%%)\n", 100*corner_ww, 100*(1-corner_ww)))
if (!is.null(corner_cells)) {
  cat("    corner WW share > 5% -> by cell (top 10):\n")
  print(utils::head(as.data.frame(corner_cells), 10))
}
# (9) runtime + ESS + post-run P^SE diagnostic
cat(sprintf("\n(9) estimation runtime = %.2f hours\n", runtime_hours))
cat(sprintf("(10) median ESS of posterior weights at theta_hat = %.1f / %d  %s\n",
            ess_med, length(unique(dat$draw_id)), if (ess_med<5) "(< 5: reweighting starving)" else "(OK)"))
# POST-RUN P^SE diagnostic (no re-estimation): per-worker mean P_SE among observed W vs SE
pse_w <- res_hat$out |> dplyr::left_join(wkr |> dplyr::select(individual_id, model_state), by="individual_id") |>
  dplyr::group_by(individual_id, model_state) |> dplyr::summarise(pse=mean(P_SE), .groups="drop")
set.seed(20260610)
sW <- pse_w |> dplyr::filter(model_state=="W");  sS <- pse_w |> dplyr::filter(model_state=="SE")
sW <- sW[sample(nrow(sW), min(100,nrow(sW))),]; sS <- sS[sample(nrow(sS), min(100,nrow(sS))),]
pse_W_med <- median(sW$pse); pse_SE_med <- median(sS$pse)
cat(sprintf("(11) post-run P^SE: median for observed W workers = %.3f (v2: 0.322, want DOWN <0.15)\n", pse_W_med))
cat(sprintf("     post-run P^SE: median for observed SE workers = %.3f (v2: 0.002, want UP >0.30)\n", pse_SE_med))
# checkpoints summary
cat("\n---- CHECKPOINTS ----\n")
if (length(chk)) for (c_ in chk) cat("    [!] ", c_, "\n") else cat("    (a)-(e) all pass.\n")
cat("=================================================================\n")

# ── Save canonical JSON (config-suffixed) ────────────────────────────────────────
out <- list(
  config = run_cfg,
  runtime_hours = runtime_hours,
  external_calibration = list(a=a_ext, eta_w_1=ext$eta_w_1,
                              w_1_P50=as.numeric(calib$w_1_P50), h_med_P50=as.numeric(calib$h_med_P50),
                              a_in_expected_range = a_in_range),
  theta_hat = as_theta(round(theta_hat,6)),
  standard_errors = list(sandwich=as.list(round(se_sand,6)), bootstrap=as.list(se_boot),
                         pseudo_inverse_used=se_singular, GtWG_rcond=rc),
  J_test = list(J_stat=J, p_value=pval, df=2),
  roy_selection = list(delta_SE=dse, delta_SE_se=se_sand[match("delta_SE",pnames)],
                       delta_SE_bounds=c(lo[9],hi[9]),
                       median_ESS=ess_med, R_draws=length(unique(dat$draw_id)),
                       post_run_P_SE_observed_W=pse_W_med, post_run_P_SE_observed_SE=pse_SE_med,
                       note="Piece1 delta_SE shifts log a^SE; Piece2 reweights conditional moments by P(observed state); shares m1-m3 unreweighted"),
  moment_residuals = lapply(1:11, function(i) list(moment_id=i, label=mlab[i],
                       data=m_data[i], model=mm_hat[i], residual=resid[i],
                       sandwich_se=mom_se[i], ci_lo=ci_lo[i], ci_hi=ci_hi[i],
                       exceeds_2se = (i %in% poor))),
  poorly_fit_moments = as.list(poor),
  sensitivity_matrix = round(Gjac,6),
  weakly_identified_parameters = as.list(weak),
  corner_ww_share = corner_ww,
  corner_ww_by_cell = if (is.null(corner_cells)) NULL else as.data.frame(corner_cells),
  checkpoints = as.list(chk))
out_path <- file.path(data_dir, sprintf("theta_hat_%s_v3.json", run_cfg))   # PIECE 1+2 output
write_json(out, out_path, auto_unbox=TRUE, na="null", pretty=TRUE, digits=6)
cat(sprintf("\n[SAVE] %s written.\n========================================\nStep 7 complete.\n========================================\n",
            basename(out_path)))
