# ==== Structural Estimation — Steps 1 & 2 (v3: filters + GI refinement + rho) =
# model_state / regime_sub / state_stable / cell are now built in Step 0 (modal
# rule, modal-based anchor drops). This step is reduced to:
#   * the empirical-analysis Table-1 filter pass (verification; U kept),
#   * cell-coverage diagnostics + pooled (W+WSE)/(SE+WSE) checkpoints,
#   * the GI-sector worker routing refinement via nafg021 (still needed),
#   * the calibration scalars (calib_scalars.json),
#   * the per-worker income shares rho_m_i, rho_r_i and the wage wedge tau_wage_i.
# Output: panel_step2_v2.parquet.
# =============================================================================

cat("========================================\n")
cat("Steps 1 & 2 (v3): filters + GI refinement + income shares\n")
cat("========================================\n\n")

if (!require("pacman")) install.packages("pacman")
pacman::p_load(arrow, dplyr, tidyr, jsonlite)

structural_dir <- "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Structural_Estimation_tIR010"
data_dir <- file.path(structural_dir, "Data")
parquet_path <- "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Data (CONFIDENTIAL)/EEmploi_2002_2013/eec2010_2024.parquet"

panel <- arrow::read_parquet(file.path(data_dir, "panel_pre_4state.parquet"))   # PATCH 2: 4-state

# ── Join nafg021n / nafg021pro2n from the parquet (absent from panel_pre) ───────
naf21 <- open_dataset(parquet_path) |>
  select(ident, noi, annee, trim, nafg021n, nafg021pro2n) |> collect() |>
  mutate(individual_id = paste0(ident, "_", noi),
         date = as.Date(paste0(annee, "-", (trim - 1) * 3 + 1, "-01"))) |>
  select(individual_id, date, nafg021n, nafg021pro2n)
panel <- panel |> left_join(naf21, by = c("individual_id", "date"))

# ── Input-column guard ──────────────────────────────────────────────────────────
required_cols <- c("individual_id", "date", "model_state", "regime_sub", "cell",
                   "model_state_wave", "extri", "nafg010n", "nafg010pro2n",
                   "nafg021n", "nafg021pro2n",
                   "soc_con_class_main", "soc_con_class_sec",
                   "abatement_class_main", "abatement_class_sec",
                   "cost_sector_main", "cost_sector_sec")
missing_cols <- setdiff(required_cols, names(panel))
if (length(missing_cols) > 0)
  stop("v3 halted — required column(s) missing: ", paste(missing_cols, collapse = ", "))

n_workers <- function(df) dplyr::n_distinct(df$individual_id)
N_start <- n_workers(panel)

# =============================================================================
# STEP 2 — empirical-analysis Table-1 filters (U kept). model_state is the modal
# state from Step 0; AZ / stc!=1 / Pluriactive / age / anchors already enforced
# upstream. Applied here as a no-op verification: drop only residual NA-cell rows.
# =============================================================================
panel <- panel |> filter(!is.na(cell))
N_final <- n_workers(panel)
cat(sprintf("[2] Table-1 filters (U kept): %s -> %s workers (NA-cell dropped %s).\n",
            format(N_start, big.mark=","), format(N_final, big.mark=","),
            format(N_start - N_final, big.mark=",")))

# Per-worker weight (first-wave extri) for the coverage diagnostic.
worker_w <- panel |> group_by(individual_id) |> arrange(date, .by_group=TRUE) |>
  summarise(w = first(extri), .groups = "drop")

# =============================================================================
# STEP 4 — calibration scalars
# =============================================================================
# PATCH 2: time-bound scalars come from step0_scalars_4state; PATCH 6.1 adds the
# externally-calibrated disutility scale a (median W worker indifference at V^W=0).
sc4 <- readRDS(file.path(data_dir, "step0_scalars_4state.rds"))
wq <- function(x, w, p){ ok <- !is.na(x) & !is.na(w) & w > 0; x <- x[ok]; w <- w[ok]
  if (!length(x)) return(NA_real_); o <- order(x); x <- x[o]; w <- w[o]; x[which(cumsum(w) >= p*sum(w))[1]] }
W_workers <- panel |> filter(as.character(model_state) == "W") |>
  group_by(individual_id) |> arrange(date, .by_group = TRUE) |>
  summarise(w_1 = first(w_1), h = first(h_pri_ann_mean), extri = first(extri), .groups = "drop")
sigma_   <- 0.7
eta_w_1_ <- 1/0.33 - sigma_                                   # = 2.330 at sigma=0.7 (PATCH 6.1)
w_1_P50  <- wq(W_workers$w_1,  W_workers$extri, 0.50)
h_med_P50<- wq(W_workers$h,    W_workers$extri, 0.50)
a_scale  <- (1 + eta_w_1_) / (1 - sigma_) *
            (w_1_P50 * h_med_P50)^(1 - sigma_) / h_med_P50^(1 + eta_w_1_)
cat(sprintf("[6.1] external a calibration: w_1_P50=%.4f  h_med_P50=%.1f  eta_w_1=%.4f  ->  a=%.6g\n",
            w_1_P50, h_med_P50, eta_w_1_, a_scale))

calib <- list(
  sigma = 0.7, M0_BIC = 82800, M0_BNC = 33200, kappa_reel = 0.45,
  kappa_vol = 2.5, rho_corr = 0.12, t_IR = 0.10, tau_soc = 0.2145,
  cost_ratio_micro_discount = 1.0, R_draws = 25L, CRN_seed = 20260514L,
  T = sc4$T, underline_h = sc4$h_underline,
  w_1_P50 = w_1_P50, h_med_P50 = h_med_P50, eta_w_1 = eta_w_1_, a = a_scale)
abatement_rate_map <- c(`1`=0.71, `2`=0.50, `3`=0.34, `99`=NA_real_)
kappa_micro_map    <- c(`1`=0.128, `2`=0.220, `3`=0.222, `4`=0.220, `99`=NA_real_)
abate_lookup <- function(code) unname(abatement_rate_map[as.character(code)])
kappa_lookup <- function(code) unname(kappa_micro_map[as.character(code)])
jsonlite::write_json(list(calib = calib, abatement_rate_map = as.list(abatement_rate_map),
                          kappa_micro_map = as.list(kappa_micro_map)),
                     path = file.path(data_dir, "calib_scalars_4state.json"),
                     auto_unbox = TRUE, na = "null", pretty = TRUE)

# =============================================================================
# STEP 5 — worker sector routing at first modal-state wave (GI refinement)
# =============================================================================
modal_rows <- panel |>
  filter(model_state_wave == as.character(model_state)) |>
  group_by(individual_id) |> arrange(date, .by_group = TRUE) |> slice(1L) |> ungroup() |>
  select(individual_id, model_state, regime_sub, nafg010n, nafg010pro2n, nafg021n, nafg021pro2n,
         abatement_class_main, abatement_class_sec, soc_con_class_main, soc_con_class_sec,
         cost_sector_main, cost_sector_sec)

disc <- calib$cost_ratio_micro_discount
# rho is computed for EVERY worker from their own sector: WSE uses the secondary
# (entrepreneurial) leg; W/WW/SE/U use the primary leg (nafg010n). This yields
# the worker's counterfactual micro/reel returns. Workers with no usable sector
# (ambiguous 99, or unemployed with empty sector) get NA -> handled in Step 6.
worker_routed <- modal_rows |>
  mutate(
    use_sec   = model_state == "WSE",
    a_s_orig  = ifelse(use_sec, abate_lookup(abatement_class_sec), abate_lookup(abatement_class_main)),
    kappa_orig= ifelse(use_sec, kappa_lookup(soc_con_class_sec),   kappa_lookup(soc_con_class_main)),
    cost_orig = ifelse(use_sec, cost_sector_sec, cost_sector_main),
    gi_flag   = ifelse(use_sec, !is.na(nafg010pro2n) & nafg010pro2n=="GI",
                                !is.na(nafg010n)     & nafg010n=="GI"),
    gi_sub    = ifelse(use_sec, nafg021pro2n, nafg021n),
    a_s_worker = dplyr::case_when(!gi_flag ~ a_s_orig,
      gi_sub=="G" ~ 0.71, gi_sub=="H" ~ 0.50, gi_sub=="I" ~ 0.50, TRUE ~ 0.71),
    kappa_m_worker = dplyr::case_when(!gi_flag ~ kappa_orig,
      gi_sub=="G" ~ 0.128, gi_sub=="H" ~ 0.220, gi_sub=="I" ~ 0.220, TRUE ~ 0.128),
    cost_sector_worker = dplyr::case_when(!gi_flag ~ cost_orig,
      gi_sub=="G" ~ 0.843, gi_sub=="H" ~ 0.65, gi_sub=="I" ~ 0.60, TRUE ~ 0.843))

gi_missing <- worker_routed |> filter(gi_flag, is.na(gi_sub))
if (nrow(gi_missing) > 0)
  stop(sprintf("v3 halted — %d GI workers have missing nafg021 sub-class.", nrow(gi_missing)))

# =============================================================================
# STEP 6 & 7 — income shares and wage wedge
# =============================================================================
worker_routed <- worker_routed |>
  mutate(
    rho_m_i    = 1 - (disc * cost_sector_worker) - (kappa_m_worker + calib$t_IR*(1 - a_s_worker)),
    rho_r_i    = (1 - cost_sector_worker) * (1 - calib$kappa_reel) * (1 - calib$t_IR),
    rho_m_orig = 1 - cost_orig - (kappa_orig + calib$t_IR*(1 - a_s_orig)),
    rho_r_orig = (1 - cost_orig) * (1 - calib$kappa_reel) * (1 - calib$t_IR))

panel <- panel |>
  left_join(worker_routed |> select(individual_id, a_s_worker, kappa_m_worker,
                                     cost_sector_worker, rho_m_i, rho_r_i), by = "individual_id") |>
  mutate(tau_wage_i = calib$tau_soc)

# =============================================================================
# DIAGNOSTICS
# =============================================================================
wl <- panel |> distinct(individual_id, cell, model_state) |>
  left_join(worker_w, by = "individual_id")

gi_dist <- worker_routed |> left_join(worker_w, by = "individual_id") |>
  filter(gi_flag) |> group_by(model_state, gi_sub) |>
  summarise(wN = sum(w, na.rm=TRUE), uN = n(), .groups = "drop") |>
  group_by(model_state) |> mutate(pct = round(100*uN/sum(uN), 1)) |> ungroup()
cat("\n[D1] Within-GI sub-class (refinement branches), by modal state:\n")
print(as.data.frame(gi_dist), row.names = FALSE)

rho_summ <- function(x){ x<-x[!is.na(x)]
  if(!length(x)) return(setNames(rep(NA_real_,9), c("mean","sd","min","p10","p25","p50","p75","p90","max")))
  c(mean=mean(x), sd=sd(x), min=min(x), p10=quantile(x,.1), p25=quantile(x,.25),
    p50=quantile(x,.5), p75=quantile(x,.75), p90=quantile(x,.9), max=max(x)) }
cat("\n[D2] rho summary — ORIGINAL vs REFINED (worker-level):\n")
for (st in c("SE","WSE")) {
  s <- worker_routed |> filter(model_state == st)
  cat(sprintf("  %s (n=%s):\n", st, format(nrow(s), big.mark=",")))
  print(round(rbind(rho_m_orig=rho_summ(s$rho_m_orig), rho_m_new=rho_summ(s$rho_m_i),
                    rho_r_orig=rho_summ(s$rho_r_orig), rho_r_new=rho_summ(s$rho_r_i)), 4))
}

nongi <- worker_routed |> filter(model_state %in% c("SE","WSE"), !gi_flag)
cat(sprintf("\n[D3] Non-GI entrepreneurial workers with rho_m_i changed > 1e-10: %d (expected 0).\n",
            sum(abs(nongi$rho_m_i - nongi$rho_m_orig) > 1e-10, na.rm = TRUE)))

le0 <- worker_routed |> filter(model_state %in% c("SE","WSE"), rho_m_i <= 0)
cat(sprintf("\n[D4] Entrepreneurial workers with rho_m_i <= 0: %d\n", nrow(le0)))
if (nrow(le0) > 0) { cat("     by nafg010n:\n"); print(table(le0$nafg010n, useNA="ifany")) }

cov2 <- wl |> group_by(cell) |>
  summarise(wN_W_WSE = sum(w[model_state %in% c("W","WSE")], na.rm=TRUE),
            uN_W_WSE = sum(model_state %in% c("W","WSE")),
            wN_SE_WSE = sum(w[model_state %in% c("SE","WSE")], na.rm=TRUE),
            uN_SE_WSE = sum(model_state %in% c("SE","WSE")), .groups="drop") |> arrange(cell)
cat("\n[D5] Per-cell pooled coverage (uN = unique individuals):\n")
print(as.data.frame(cov2 |> mutate(across(starts_with("wN"), ~round(.)))), row.names = FALSE)
cat("\n[D6] calib:\n"); print(unlist(calib))

# =============================================================================
# CHECKPOINTS
# =============================================================================
fails <- character(0)
fail_a1 <- cov2 |> filter(uN_W_WSE < 20); fail_a2 <- cov2 |> filter(uN_SE_WSE < 20)
if (nrow(fail_a1) > 0) { fails <- c(fails, sprintf("(a1) %d cells < 20 (W+WSE)", nrow(fail_a1)))
  cat("\n[CHK a1] FAIL:\n"); print(as.data.frame(fail_a1), row.names=FALSE)
} else cat("\n[CHK a1] PASS — all cells >= 20 (W+WSE).\n")
if (nrow(fail_a2) > 0) { fails <- c(fails, sprintf("(a2) %d cells < 20 (SE+WSE)", nrow(fail_a2)))
  cat("[CHK a2] FAIL:\n"); print(as.data.frame(fail_a2), row.names=FALSE)
} else cat("[CHK a2] PASS — all cells >= 20 (SE+WSE).\n")

ent <- worker_routed |> filter(model_state %in% c("SE","WSE"))
v <- ent$rho_m_i[!is.na(ent$rho_m_i)]; frac_b1 <- mean(v > -0.10)
cat(sprintf("[CHK b1] rho_m_i > -0.10: %.2f%% of %s.\n", 100*frac_b1, format(length(v), big.mark=",")))
if (frac_b1 < 0.99) fails <- c(fails, "(b1) rho_m_i <99% above -0.10")
vr <- ent$rho_r_i[!is.na(ent$rho_r_i)]; frac_b2 <- mean(vr > 0 & vr < 1)
cat(sprintf("[CHK b2] rho_r_i in (0,1): %.2f%% of %s.\n", 100*frac_b2, format(length(vr), big.mark=",")))
if (frac_b2 < 0.99) fails <- c(fails, "(b2) rho_r_i <99% in (0,1)")
cov_rho <- mean(!is.na(ent$rho_m_i) & !is.na(ent$rho_r_i))
cat(sprintf("[CHK c] rho non-NA coverage among SE+WSE: %.2f%%.\n", 100*cov_rho))
if (cov_rho < 0.95) fails <- c(fails, "(c) rho coverage <95%")
# rho is now computed for EVERY worker (counterfactual entrepreneurial returns
# from their own sector). Report coverage by state; NA only where the sector is
# unusable (ambiguous 99, or unemployed with no current sector).
cat("[D7] rho non-NA coverage by model_state (counterfactual returns for all):\n")
print(worker_routed |> group_by(model_state) |>
  summarise(n = n(), rho_cov = round(mean(!is.na(rho_m_i) & !is.na(rho_r_i)), 3),
            .groups = "drop") |> as.data.frame())

if (length(fails) > 0) {
  cat("\n========================================\nHALT before save — checkpoint failures:\n  ",
      paste(fails, collapse="\n  "), "\ncalib_scalars_4state.json updated; panel_step2_v6.parquet NOT written.\n========================================\n")
  stop("Checkpoint(s) failed: ", paste(fails, collapse="; "))
}

# =============================================================================
# SAVE — drop transient cols (nafg021 + per-wave label used only for routing)
# =============================================================================
panel_out <- panel |> select(-nafg021n, -nafg021pro2n, -model_state_wave)
arrow::write_parquet(panel_out, file.path(data_dir, "panel_step2_v6.parquet"))
cat("\n[SAVE] panel_step2_v6.parquet written.\n")
cat("========================================\nSteps 1 & 2 (v3) complete.\n========================================\n")
