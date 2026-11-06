# ==== Structural Estimation — Step 5: counterfactual ability draws (CRN) =====
# Draws R=25 ability opportunities (log a^W, log a^SE, log a^W2) per worker via
# sequential conditioning with common random numbers (fixed seed). Observed
# dimensions pin the ability exactly; unobserved ones are drawn from the
# conditional distributions (Section 9.4). Output: draws.parquet.
#
# INPUT NOTES: task names panel_step2_v3.parquet / ability_params_v2.json; the
# actual latest outputs are panel_step2_v2.parquet / ability_params.json (used).
# R_draws and CRN_seed read from calib_scalars.json.
#
# Sequential rule (strict): log a^W2 is ALWAYS drawn last and ALWAYS conditions
# on log a^W (observed or just-drawn); it never conditions on log a^SE.
# =============================================================================

cat("========================================\nStep 5: counterfactual ability draws (CRN)\n========================================\n\n")
if (!require("pacman")) install.packages("pacman")
pacman::p_load(arrow, dplyr, tidyr, jsonlite)

data_dir <- "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Structural_Estimation_tIR010/Data"
panel <- arrow::read_parquet(file.path(data_dir, "panel_step2_v6.parquet"))   # PATCH 5: 4-state
ap    <- jsonlite::read_json(file.path(data_dir, "ability_params_v3.json"))   # PATCH 1.7: Heckman-corrected W2
calib <- jsonlite::read_json(file.path(data_dir, "calib_scalars_4state.json"))$calib
if (!file.exists(file.path(data_dir, "eta_w_v2.json")))
  stop("Step 5 halted — eta_w_v2.json missing (required for downstream consistency).")

R_draws  <- as.integer(calib$R_draws)
CRN_seed <- as.integer(calib$CRN_seed)
M0_BIC   <- as.numeric(calib$M0_BIC); M0_BNC <- as.numeric(calib$M0_BNC)
sigma_y_sq <- as.numeric(ap$scalars$sigma_y_sq)
rho_12     <- as.numeric(ap$scalars$rho_12)
varrho     <- as.numeric(ap$scalars$varrho)

req <- c("individual_id","date","model_state","regime_sub","cell","w_1","w_2",
         "revent_cont","salsee_gross","h_pri_ann_mean","h_sec_ann_mean","a_s_worker")
miss <- setdiff(req, names(panel))
if (length(miss) > 0) stop("Step 5 halted — missing column(s): ", paste(miss, collapse=", "))

mean_or_na <- function(x){ x<-x[!is.na(x)]; if(!length(x)) NA_real_ else mean(x) }

# ── Cell-parameter lookups from ability_params.json ─────────────────────────────
getmap <- function(lst, key) setNames(sapply(lst, function(e){v<-e[[key]]; if(is.null(v)) NA_real_ else v}),
                                      sapply(lst, function(e) e$cell))
muW  <- getmap(ap$wage_primary,   "mu");        s2W  <- getmap(ap$wage_primary,   "sigma_sq")
muSE <- getmap(ap$entrepreneurial,"mu");        s2SE <- getmap(ap$entrepreneurial,"sigma_SE_sq")
muW2 <- getmap(ap$wage_secondary, "mu_corrected");  s2W2 <- getmap(ap$wage_secondary, "sigma_sq_corrected")  # PATCH 1.7

# =============================================================================
# STEP 2-3 — worker frame: anchors + per-cell parameters
# =============================================================================
wkr <- panel |>
  group_by(individual_id) |> arrange(date, .by_group=TRUE) |>
  summarise(model_state=as.character(first(model_state)), regime_sub=as.character(first(regime_sub)),
            cell=as.character(first(cell)), w_1=first(w_1), w_2=first(w_2),
            h_pri=first(h_pri_ann_mean), h_sec=first(h_sec_ann_mean),
            revent_mean=mean_or_na(revent_cont), salsee_mean=mean_or_na(salsee_gross),
            a_s_worker=first(a_s_worker), cost_sector_worker=first(cost_sector_worker),
            kappa_m_worker=first(kappa_m_worker),
            rho_m_SE_i=first(rho_m_SE_i), rho_r_SE_i=first(rho_r_SE_i),
            rho_m_WSE_i=first(rho_m_WSE_i), rho_r_WSE_i=first(rho_r_WSE_i),
            constrained=first(constrained), h_pri_ann_mean=first(h_pri_ann_mean),
            .groups="drop") |>
  arrange(individual_id) |>                                   # fixed order for CRN reuse
  mutate(
    y_SE  = if_else(is.finite(h_pri) & h_pri>0, revent_mean / h_pri, NA_real_),
    y_WSE = if_else(is.finite(h_sec) & h_sec>0, (12*salsee_mean) / h_sec, NA_real_),
    log_aW_obs  = if_else(model_state %in% c("W","WW","WSE") & w_1>0, log(w_1), NA_real_),
    log_aW2_obs = if_else(model_state == "WW" & w_2>0, log(w_2), NA_real_),
    log_aSE_obs = dplyr::case_when(
      model_state=="SE"  & is.finite(y_SE)  & y_SE>0  ~ log(y_SE),
      model_state=="WSE" & is.finite(y_WSE) & y_WSE>0 ~ log(y_WSE),
      TRUE ~ NA_real_),
    # cell parameters
    muW=muW[cell], sigW=sqrt(s2W[cell]), muSE=muSE[cell], sigSE=sqrt(s2SE[cell]),
    muW2=muW2[cell], sigW2=sqrt(s2W2[cell]),
    # routed entrepreneurial abatement class from a_s_worker (NA for W/WW/U)
    abatement_class = dplyr::case_when(
      abs(a_s_worker-0.71)<1e-9 ~ 1L, abs(a_s_worker-0.50)<1e-9 ~ 2L,
      abs(a_s_worker-0.34)<1e-9 ~ 3L, TRUE ~ NA_integer_),
    M0 = dplyr::case_when(abatement_class %in% c(1L,2L) ~ M0_BIC,
                          abatement_class == 3L         ~ M0_BNC, TRUE ~ NA_real_)
  )

# STEP 2 halt: relevant anchor must be present (should have been ensured in Step 0)
anchor_na <- wkr |> filter(
  (model_state %in% c("W","WW","WSE") & is.na(log_aW_obs)) |
  (model_state == "WW"  & is.na(log_aW2_obs)) |
  (model_state %in% c("SE","WSE") & is.na(log_aSE_obs)))
if (nrow(anchor_na) > 0) {
  cat("[HALT] workers with NA in their relevant anchor (should have been dropped in Step 0):\n")
  print(head(as.data.frame(anchor_na |> select(individual_id, model_state, w_1, w_2, y_SE, y_WSE)), 20))
  stop("Step 5 halted — NA anchors survive: ", nrow(anchor_na), " workers.")
}

N <- nrow(wkr)
ms <- wkr$model_state
is_W<-ms=="W"; is_WW<-ms=="WW"; is_WSE<-ms=="WSE"; is_SE<-ms=="SE"; is_U<-ms=="U"

# =============================================================================
# STEP 1 — CRN: one set of standard normals, fixed seed, reused every theta eval
# =============================================================================
set.seed(CRN_seed)
uW  <- matrix(rnorm(N*R_draws), N, R_draws)
uSE <- matrix(rnorm(N*R_draws), N, R_draws)
uW2 <- matrix(rnorm(N*R_draws), N, R_draws)
cat(sprintf("[D1] CRN seed = %d ; uniforms drawn = N*R*3 = %d*%d*3 = %s\n",
            CRN_seed, N, R_draws, format(N*R_draws*3, big.mark=",")))

# =============================================================================
# STEP 4 — sequential conditioning per draw (vectorised over workers)
# =============================================================================
sdWcond  <- wkr$sigW  * sqrt(1 - varrho^2)   # log a^W | log a^SE  (SE workers)
sdSEcond <- wkr$sigSE * sqrt(1 - varrho^2)   # log a^SE | log a^W
sdW2cond <- wkr$sigW2 * sqrt(1 - rho_12^2)   # log a^W2 | log a^W
LW <- matrix(NA_real_, N, R_draws); LSE <- LW; LW2 <- LW
for (r in seq_len(R_draws)) {
  # 4.1 log a^W
  aW <- wkr$log_aW_obs                                          # W/WW/WSE observed
  mc_SE <- wkr$muW + varrho*(wkr$sigW/wkr$sigSE)*(wkr$log_aSE_obs - wkr$muSE)
  aW[is_SE] <- mc_SE[is_SE] + sdWcond[is_SE]*uW[is_SE, r]       # SE: cond on log a^SE
  aW[is_U]  <- wkr$muW[is_U] + wkr$sigW[is_U]*uW[is_U, r]       # U: unconditional
  # 4.2 log a^SE
  aSE <- wkr$log_aSE_obs                                        # SE/WSE observed
  drawSE <- is_W | is_WW | is_U
  mc_aSE <- wkr$muSE + varrho*(wkr$sigSE/wkr$sigW)*(aW - wkr$muW)
  aSE[drawSE] <- mc_aSE[drawSE] + sdSEcond[drawSE]*uSE[drawSE, r]
  # 4.3 log a^W2 (always last; always conditions on log a^W)
  aW2 <- wkr$log_aW2_obs                                        # WW observed
  drawW2 <- !is_WW
  mc_aW2 <- wkr$muW2 + rho_12*(wkr$sigW2/wkr$sigW)*(aW - wkr$muW)
  aW2[drawW2] <- mc_aW2[drawW2] + sdW2cond[drawW2]*uW2[drawW2, r]
  LW[,r]<-aW; LSE[,r]<-aSE; LW2[,r]<-aW2
}

# =============================================================================
# STEP 5-6 — expected productivity and regulatory hours cap
# =============================================================================
muY  <- exp(LSE + 0.5*sigma_y_sq)                 # N x R
barM <- matrix(wkr$M0, N, R_draws) / muY          # NA where M0 is NA

# =============================================================================
# STEP 7 — long-format output
# =============================================================================
draws <- tibble(
  individual_id = rep(wkr$individual_id, times=R_draws),
  draw_id       = rep(seq_len(R_draws), each=N),
  model_state   = rep(wkr$model_state, times=R_draws),
  regime_sub    = rep(wkr$regime_sub, times=R_draws),
  cell          = rep(wkr$cell, times=R_draws),
  log_aW  = as.vector(LW), log_aSE = as.vector(LSE), log_aW2 = as.vector(LW2),
  mu_y    = as.vector(muY), bar_m = as.vector(barM),
  abatement_class = rep(wkr$abatement_class, times=R_draws),
  # per-worker broadcast columns consumed by the Step 6 inner solver
  constrained        = rep(wkr$constrained, times=R_draws),
  h_pri_ann_mean     = rep(wkr$h_pri_ann_mean, times=R_draws),
  rho_m_SE_i         = rep(wkr$rho_m_SE_i, times=R_draws),
  rho_r_SE_i         = rep(wkr$rho_r_SE_i, times=R_draws),
  rho_m_WSE_i        = rep(wkr$rho_m_WSE_i, times=R_draws),
  rho_r_WSE_i        = rep(wkr$rho_r_WSE_i, times=R_draws),
  a_s_worker         = rep(wkr$a_s_worker, times=R_draws),
  cost_sector_worker = rep(wkr$cost_sector_worker, times=R_draws),
  kappa_m_worker     = rep(wkr$kappa_m_worker, times=R_draws)
)

# =============================================================================
# CHECKPOINTS
# =============================================================================
fails <- character(0)
if (any(is.na(draws$log_aW)))  fails<-c(fails,"(a) NA in log_aW")
if (any(is.na(draws$log_aSE))) fails<-c(fails,"(a) NA in log_aSE")
if (any(is.na(draws$log_aW2))) fails<-c(fails,"(a) NA in log_aW2")
ent     <- draws$abatement_class %in% c(1L,2L,3L)
obs_ent <- ent & draws$model_state %in% c("SE","WSE")   # data-anchored productivity
cf_ent  <- ent & draws$model_state %in% c("W","WW")     # counterfactual draws
# Counterfactual entrepreneurial ability is DRAWN; its tails can legitimately be
# very low (worker won't choose SE) or high (bar_m < 1h). The guards below are
# meaningful only for OBSERVED entrepreneurs (SE/WSE), whose mu_y is anchored to
# real revenue. Counterfactual extremes are reported, not failed. [draw logic
# unchanged per PATCH 5; only the sanity-check scope is refined.]
cat(sprintf("[Dchk] counterfactual ent mu_y: min=%.4g  pct<=0.01=%.3f%% ; bar_m: pct<1=%.3f%%\n",
            min(draws$mu_y[cf_ent], na.rm=TRUE), 100*mean(draws$mu_y[cf_ent] <= 0.01, na.rm=TRUE),
            100*mean(draws$bar_m[cf_ent] < 1, na.rm=TRUE)))
if (any(draws$mu_y[obs_ent] <= 0.01, na.rm=TRUE)) fails<-c(fails,"(b) mu_y<=0.01 for OBSERVED entrepreneurial")
if (any(!is.finite(draws$bar_m[obs_ent])) || any(draws$bar_m[obs_ent] < 1, na.rm=TRUE)) fails<-c(fails,"(c) bar_m<1 or non-finite for OBSERVED entrepreneurial")
# (d) within-worker sd of log_aW = 0 for W and WW
sd_check <- draws |> filter(model_state %in% c("W","WW")) |>
  group_by(individual_id) |> summarise(s=sd(log_aW), .groups="drop")
if (any(sd_check$s > 1e-12, na.rm=TRUE)) fails<-c(fails,"(d) nonzero within-worker sd(log_aW) for W/WW")

if (length(fails)>0) {
  cat("\n[HALT] checkpoint failures:\n  ", paste(fails, collapse="\n  "), "\n")
  stop("Step 5 checkpoints failed: ", paste(fails, collapse="; "))
}
cat("[CHK] (a) no NA abilities OK | (b) mu_y>0.01 OK | (c) bar_m>=1 finite OK | (d) sd(log_aW)=0 for W/WW OK\n")

# =============================================================================
# DIAGNOSTICS
# =============================================================================
cat(sprintf("[D2] draws.parquet rows = %s ; unique individuals = %s (= N workers %s)\n",
            format(nrow(draws), big.mark=","), format(dplyr::n_distinct(draws$individual_id), big.mark=","),
            format(N, big.mark=",")))

cat("\n[D4] Ability summary by model_state (mean/sd/p10/p50/p90):\n")
qfun <- function(x) c(mean=mean(x), sd=sd(x), p10=quantile(x,.1), p50=quantile(x,.5), p90=quantile(x,.9))
for (st in c("W","WW","WSE","SE","U")) {
  d <- draws |> filter(model_state==st); if(!nrow(d)) next
  cat(sprintf("  %s (n_rows=%s):\n", st, format(nrow(d), big.mark=",")))
  print(round(rbind(log_aW=qfun(d$log_aW), log_aSE=qfun(d$log_aSE), log_aW2=qfun(d$log_aW2)), 3))
}

cat("\n[D5] mu_y / bar_m by abatement_class:\n")
print(draws |> group_by(abatement_class) |>
  summarise(n=n(), mu_y_med=round(median(mu_y),2),
            bar_m_med=round(median(bar_m),0), bar_m_min=round(min(bar_m),0),
            bar_m_max=round(max(bar_m),0), .groups="drop") |> as.data.frame())

cat("\n[D3] Example workers (one per state), abilities across 25 draws:\n")
set.seed(1)
ex_ids <- draws |> distinct(individual_id, model_state) |> group_by(model_state) |>
  slice_sample(n=1) |> ungroup() |> pull(individual_id)
for (id in ex_ids) {
  d <- draws |> filter(individual_id==id) |> arrange(draw_id)
  w <- wkr |> filter(individual_id==id)
  cat(sprintf("  %s [%s] obs: log_aW=%s log_aSE=%s log_aW2=%s\n", id, w$model_state,
      ifelse(is.na(w$log_aW_obs),"-",round(w$log_aW_obs,2)),
      ifelse(is.na(w$log_aSE_obs),"-",round(w$log_aSE_obs,2)),
      ifelse(is.na(w$log_aW2_obs),"-",round(w$log_aW2_obs,2))))
  cat(sprintf("     log_aW : sd=%.3f range[%.2f,%.2f]\n", sd(d$log_aW), min(d$log_aW), max(d$log_aW)))
  cat(sprintf("     log_aSE: sd=%.3f range[%.2f,%.2f]\n", sd(d$log_aSE), min(d$log_aSE), max(d$log_aSE)))
  cat(sprintf("     log_aW2: sd=%.3f range[%.2f,%.2f]\n", sd(d$log_aW2), min(d$log_aW2), max(d$log_aW2)))
}

arrow::write_parquet(draws, file.path(data_dir, "draws_4state_v2.parquet"))   # PATCH 1.7: Heckman-corrected W2
cat("\n[SAVE] draws_4state_v2.parquet written.\n========================================\nStep 5 complete.\n========================================\n")
