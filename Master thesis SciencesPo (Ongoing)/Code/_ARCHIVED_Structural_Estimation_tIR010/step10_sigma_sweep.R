# ==== Structural Estimation — Step 10: sigma sensitivity + reestimation ========
# Tests the agreed package of changes, in isolation from the (still-pending)
# imputation fix:
#   (i)   gamma_MH as an ADDITIVE fixed dual-job cost (already in step6 solver),
#         bound widened to [0,12];
#   (ii)  a calibrated by HOURS-MATCHING (drop the (1+eta)/(1-sigma) prefactor):
#         a(sigma) = w_1_P50^(1-sigma) * h_med_P50^(-(sigma+eta_w1)),  eta_w1=1/0.33-sigma;
#   (iii) sigma swept over [0.5, 1.2] (Chetty); reports Xi = a*T^(1+eta) too.
# For each sigma we RE-FIT theta (8 params, delta_SE=0) by diagonal-weight GMM
# (Sobol multistart + Nelder-Mead) and report the fit, the implied shares, the
# sorting diagnostic (observed-W vs observed-SE P_SE), and Xi.
# Reuses the EXACT moments of step7. Read-only on Data/. Output: Data/sigma_sweep.json
# =============================================================================
if (!require("pacman")) install.packages("pacman")
pacman::p_load(arrow, dplyr, jsonlite, statmod, randtoolbox)
structural_dir <- "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Structural_Estimation_tIR010"
data_dir <- file.path(structural_dir, "Data")
source(file.path(structural_dir, "step6_inner_solver.R"))
options(solver_ncores = max(1, parallel::detectCores() - 2))

panel <- read_parquet(file.path(data_dir, "panel_step2_v6.parquet"))
draws <- read_parquet(file.path(data_dir, "draws_4state_v2.parquet"))
calib <- read_json(file.path(data_dir, "calib_scalars_4state.json"))$calib
s2y   <- as.numeric(read_json(file.path(data_dir, "ability_params.json"))$scalars$sigma_y_sq)
sc0   <- readRDS(file.path(data_dir, "step0_scalars_4state.rds"))
gh    <- statmod::gauss.quad(9, "hermite")
w1P50 <- as.numeric(calib$w_1_P50); hmedP50 <- as.numeric(calib$h_med_P50); Tend <- sc0$T

ase_obs <- draws |> group_by(individual_id) |> summarise(log_aSE_obs=first(log_aSE), .groups="drop")
wkr <- panel |> group_by(individual_id) |> arrange(date, .by_group=TRUE) |>
  summarise(model_state=as.character(first(model_state)), regime_sub=as.character(first(regime_sub)),
            constrained=first(constrained), extri=first(extri),
            h_pri=first(h_pri_ann_mean), h_sec=first(h_sec_ann_mean), .groups="drop") |>
  left_join(draws |> distinct(individual_id, abatement_class), by="individual_id") |>
  left_join(ase_obs, by="individual_id")

wmean <- function(x,w){ ok<-is.finite(x)&is.finite(w)&w>0; sum(x[ok]*w[ok])/sum(w[ok]) }
wvar  <- function(x,w){ ok<-is.finite(x)&is.finite(w)&w>0; m<-wmean(x[ok],w[ok]); sum(w[ok]*(x[ok]-m)^2)/sum(w[ok]) }
data_moments <- function(d) {
  W <- sum(d$extri); sh <- function(mask) sum(d$extri[mask])/W
  se <- d$model_state=="SE"; dual <- d$model_state %in% c("WW","WSE")
  m1 <- sh(se); m2 <- sh(dual); m3 <- sh(d$model_state=="WSE")/m2
  cww <- d$model_state=="WW" & !is.na(d$constrained) & d$constrained==1
  m4 <- wvar(log(d$h_sec[cww]), d$extri[cww]); m5 <- wvar(log(d$h_pri[se]), d$extri[se])
  mic <- se & d$regime_sub=="micro"; ree <- se & d$regime_sub=="reel"
  m6 <- wmean(log(d$h_pri[mic]), d$extri[mic]); m7 <- wmean(log(d$h_pri[ree]), d$extri[ree])
  msec <- function(k){ sk <- se & !is.na(d$abatement_class) & d$abatement_class==k
    den <- sum(d$extri[sk]); if (!is.finite(den)||den==0) return(NA_real_)
    sum(d$extri[sk & d$regime_sub=="micro"], na.rm=TRUE)/den }
  m8 <- msec(1); m9 <- msec(2); m10 <- msec(3); m11 <- wmean(d$log_aSE_obs[se], d$extri[se])
  c(m1,m2,m3,m4,m5,m6,m7,m8,m9,m10,m11)
}
model_moments <- function(o, meta, delta_SE=0) {
  w <- meta$extri; ms <- as.character(meta$model_state); R <- length(unique(meta$draw_id))
  Wtot <- sum(tapply(w, meta$individual_id, function(z) z[1]))
  sh <- function(P) sum(w * P) / (R * Wtot)
  m1 <- sh(o$P_SE); m2 <- sh(o$P_WW)+sh(o$P_WSE); m3 <- sh(o$P_WSE)/m2
  p_obs <- ifelse(ms=="W", o$P_W, ifelse(ms=="WW", o$P_WW, ifelse(ms=="WSE", o$P_WSE, o$P_SE)))
  denom <- ave(p_obs, meta$individual_id, FUN=sum)
  wt <- ifelse(is.finite(denom)&denom>0, p_obs/denom, 1/R)
  cwmean <- function(x,mask){ ww<-(w*wt)[mask]; xx<-x[mask]; ok<-is.finite(xx)&is.finite(ww)&ww>0; if(!sum(ok))return(NA_real_); sum(xx[ok]*ww[ok])/sum(ww[ok]) }
  cwvar  <- function(x,mask){ ww<-(w*wt)[mask]; xx<-x[mask]; ok<-is.finite(xx)&is.finite(ww)&ww>0; if(!sum(ok))return(NA_real_); m<-sum(xx[ok]*ww[ok])/sum(ww[ok]); sum(ww[ok]*(xx[ok]-m)^2)/sum(ww[ok]) }
  cww <- ms=="WW" & !is.na(meta$constrained) & meta$constrained==1; se <- ms=="SE"
  m4 <- cwvar(log(o$h_w2_in_WW), cww); m5 <- cwvar(log(o$h_se_in_SE), se)
  mic <- se & o$regime_model_SE=="micro"; ree <- se & o$regime_model_SE=="reel"
  m6 <- cwmean(log(o$h_se_in_SE), mic); m7 <- cwmean(log(o$h_se_in_SE), ree)
  msec <- function(k){ sk <- se & !is.na(meta$abatement_class) & meta$abatement_class==k
    den <- sum((w*wt)[sk], na.rm=TRUE); if(!is.finite(den)||den==0) return(NA_real_)
    sum((w*wt)[sk & o$regime_model_SE=="micro"], na.rm=TRUE)/den }
  m8 <- msec(1); m9 <- msec(2); m10 <- msec(3)
  m11 <- sum(w*o$P_SE*(meta$log_aSE+delta_SE), na.rm=TRUE)/sum(w*o$P_SE, na.rm=TRUE)
  c(m1,m2,m3,m4,m5,m6,m7,m8,m9,m10,m11)
}
m_data <- data_moments(wkr)

# diagonal stage-1 weights = 1/Var_boot of the data moments (worker resample)
set.seed(20260514); B <- 150; ids_all <- wkr$individual_id
bm <- replicate(B, { s <- sample(seq_len(nrow(wkr)), replace=TRUE); data_moments(wkr[s,]) })
mse <- apply(bm, 1, sd, na.rm=TRUE); Wdiag <- 1/pmax(mse,1e-8)^2

# solver sample
set.seed(20260514); ids <- sample(ids_all, min(2000, length(ids_all)))
dat <- draws |> filter(individual_id %in% ids)
meta <- dat |> left_join(wkr |> select(individual_id, extri), by="individual_id")

# sigma-dependent external block (HOURS-MATCHED a; no prefactor)
ext_sigma <- function(sig){ eta <- 1/0.33 - sig
  list(sigma=sig, eta_w_1=eta, sigma_y_sq=s2y, T=Tend, underline_h=sc0$h_underline,
       a = w1P50^(1-sig) * hmedP50^(-(sig+eta)), gh_z=gh$nodes, gh_w=gh$weights) }

pnames <- c("gamma","gamma_MH","phi","eta_w_2","eta_se","S_L","S_H","tau")
lo <- c(0.2,0.0,0.1,0.05,0.5,0,  50,0.0)
hi <- c(2.0,12.0,1.0,5.0,3.5,200,600,1.0)
obj <- function(v, ext){
  if (any(v<lo) || any(v>hi)) return(1e12)
  th <- as.list(setNames(v, pnames)); th$delta_SE <- 0
  o <- tryCatch(solve_inner_par(th, dat, ext)$out, error=function(e) NULL); if (is.null(o)) return(1e12)
  mm <- model_moments(o, meta, 0); g <- mm - m_data; g[!is.finite(g)] <- 0
  sum(Wdiag * g^2)
}
fit_sigma <- function(sig, K=3, maxit=60){
  ext <- ext_sigma(sig)
  sob <- randtoolbox::sobol(K, dim=8, scrambling=1, seed=20260514)
  best <- NULL
  for (k in seq_len(K)){ v0 <- lo + sob[k,]*(hi-lo)
    r <- tryCatch(optim(v0, obj, ext=ext, method="Nelder-Mead", control=list(maxit=maxit, reltol=1e-3)), error=function(e) NULL)
    if (!is.null(r) && (is.null(best) || r$value < best$value)) best <- r }
  th <- as.list(setNames(best$par, pnames)); th$delta_SE <- 0
  o <- solve_inner_par(th, dat, ext)$out
  mm <- model_moments(o, meta, 0)
  # sorting diagnostic: mean model P_SE by OBSERVED state
  msd <- as.character(meta$model_state)
  pse_W  <- mean(o$P_SE[msd=="W"]);  pse_SE <- mean(o$P_SE[msd=="SE"])
  list(sigma=sig, eta_w1=ext$eta_w_1, a=ext$a, Xi=ext$a*Tend^(1+ext$eta_w_1),
       obj=best$value, theta=best$par,
       SE_share=mm[1], dual_share=mm[2], W_share=1-mm[1]-mm[2], WSE_of_dual=mm[3],
       m_model=mm, pse_obsW=pse_W, pse_obsSE=pse_SE)
}

SIGMAS <- c(0.5,0.7,0.8,0.9,0.95,1.1,1.2)
cat(sprintf("Data shares: SE=%.3f dual=%.3f (W=%.3f) ; m11(data)=%.3f\n", m_data[1], m_data[2], 1-m_data[1]-m_data[2], m_data[11]))
cat(sprintf("%5s %7s %9s %8s | %6s %6s %6s %6s | %7s %7s | %6s %6s %6s\n",
            "sigma","eta_w1","Xi","obj","W","dual","SE","WSE/d","gamma","g_MH","phi","P_SE|W","P_SE|SE"))
res <- list()
for (sg in SIGMAS){
  r <- fit_sigma(sg)
  res[[as.character(sg)]] <- r
  cat(sprintf("%5.2f %7.2f %9.3g %8.3g | %6.3f %6.3f %6.3f %6.3f | %7.2f %6.2f %6.2f | %6.3f %6.3f\n",
      r$sigma, r$eta_w1, r$Xi, r$obj, r$W_share, r$dual_share, r$SE_share, r$WSE_of_dual,
      r$theta[1], r$theta[2], r$theta[3], r$pse_obsW, r$pse_obsSE))
}
write_json(res, file.path(data_dir,"sigma_sweep.json"), auto_unbox=TRUE, na="null", pretty=TRUE, digits=6)
cat("\n[step10] sigma sweep complete -> Data/sigma_sweep.json\n")
cat("Target: W~0.89 dual~0.026 SE~0.084 ; sorting should give P_SE|SE >> P_SE|W (currently inverted).\n")
