# ==== Structural Estimation — Step 4 (LAGGED): wage disutility curvatures ====
# Patched to address division bias: regress wave-6 hours on the WAVE-1 wage
# (built from wave-1 earnings AND wave-1 hours). Measurement error in hours at
# wave 1 (in the wage denominator) is independent of that at wave 6 (the LHS),
# so hours no longer appear on both sides. Output: eta_w.json (spec flag set).
#
# INPUT NOTE: task names panel_step2_v3.parquet; no v3 exists. Per the established
# convention, the latest patch-chain output panel_step2_v2.parquet is used.
# Waves are identified by date within worker: wave 1 = earliest, wave 6 = latest.
# Workers with a single wave (wave1 == wave6) are dropped (lagged design needs
# two distinct waves).
# =============================================================================

cat("========================================\nStep 4 (lagged): wage disutility curvatures\n========================================\n\n")
if (!require("pacman")) install.packages("pacman")
pacman::p_load(arrow, dplyr, sandwich, lmtest, jsonlite)

data_dir <- "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Structural_Estimation_tIR010/Data"
panel <- arrow::read_parquet(file.path(data_dir, "panel_step2_v2.parquet"))
calib <- jsonlite::read_json(file.path(data_dir, "calib_scalars.json"))$calib
sigma <- as.numeric(calib$sigma)   # 0.7

req <- c("individual_id","date","model_state","salmee_gross","salsee_gross","hhc","nbtot",
         "stplc","stmn","nbenfind","age","cell","extri")
miss <- setdiff(req, names(panel))
if (length(miss) > 0) stop("Step 4 halted — missing column(s): ", paste(miss, collapse=", "))
if (all(is.na(panel$date))) stop("Step 4 halted — `date` missing; wave structure cannot be identified.")

hc1_row <- function(model, term) {
  ct <- lmtest::coeftest(model, vcov. = sandwich::vcovHC(model, type="HC1"))
  c(est=ct[term,1], se=ct[term,2], t=ct[term,3], p=ct[term,4])
}

# ── STEP 1: per-worker wave-1 wage and wave-6 hours ─────────────────────────────
w1 <- panel |> group_by(individual_id) |> slice_min(date, n=1, with_ties=FALSE) |> ungroup() |>
  transmute(individual_id, date_w1=date, salmee_w1=salmee_gross, salsee_w1=salsee_gross,
            hhc_w1=hhc, nbtot_w1=nbtot)
w6 <- panel |> group_by(individual_id) |> slice_max(date, n=1, with_ties=FALSE) |> ungroup() |>
  transmute(individual_id, date_w6=date, hhc_w6=hhc, nbtot_w6=nbtot, stplc_w6=stplc,
            stmn_w6=stmn, nbenfind_w6=nbenfind, age_w6=age, extri_w6=extri,
            cell=cell, model_state=as.character(model_state))

wkr <- inner_join(w1, w6, by="individual_id") |>
  filter(date_w6 > date_w1) |>                       # distinct wave1 / wave6
  mutate(
    w_1_wave1 = if_else(!is.na(salmee_w1) & !is.na(hhc_w1) & hhc_w1 > 0,
                        (12*salmee_w1)/(52*hhc_w1), NA_real_),
    sec_h_w1  = nbtot_w1 - hhc_w1,
    w_2_wave1 = if_else(!is.na(salsee_w1) & !is.na(nbtot_w1) & !is.na(hhc_w1) & sec_h_w1 > 0,
                        (12*salsee_w1)/(52*sec_h_w1), NA_real_),
    h_pri_wave6 = if_else(!is.na(hhc_w6), 52*hhc_w6, NA_real_),
    h_sec_wave6 = if_else(!is.na(hhc_w6) & !is.na(nbtot_w6), pmax(52*(nbtot_w6-hhc_w6), 0), NA_real_),
    constrained_wave6 = dplyr::case_when(
      is.na(stplc_w6) & is.na(stmn_w6) ~ NA_real_,
      (!is.na(stplc_w6) & stplc_w6==1) | (!is.na(stmn_w6) & stmn_w6==1) ~ 1,
      TRUE ~ 0),
    nbenfind_wave6 = pmin(nbenfind_w6, 5),
    age_wave6 = age_w6, extri = extri_w6,
    w_1_wave1 = if_else(is.finite(w_1_wave1), w_1_wave1, NA_real_),
    w_2_wave1 = if_else(is.finite(w_2_wave1), w_2_wave1, NA_real_)
  )
cat(sprintf("[setup] %d workers with >=2 distinct waves (wave1/wave6 identified).\n", nrow(wkr)))

# ── STEP 2: primary leg (W, constrained_wave6 = 0) ──────────────────────────────
nW <- sum(wkr$model_state=="W")
d1 <- wkr |> filter(model_state=="W", !is.na(constrained_wave6), constrained_wave6==0)
nW_c0 <- nrow(d1)
d1 <- d1 |> filter(!is.na(w_1_wave1), w_1_wave1>0, !is.na(h_pri_wave6), h_pri_wave6>0,
                   is.finite(age_wave6), is.finite(nbenfind_wave6), !is.na(cell),
                   is.finite(extri), extri>0)
n1 <- nrow(d1)
cat(sprintf("[D1] Primary waterfall: W=%d -> constrained_w6=0: %d -> complete: %d\n", nW, nW_c0, n1))

m1 <- lm(log(h_pri_wave6) ~ log(w_1_wave1) + age_wave6 + I(age_wave6^2) + nbenfind_wave6 + cell,
         data=d1, weights=extri)
b1 <- hc1_row(m1, "log(w_1_wave1)"); r2_1 <- summary(m1)$r.squared
corr1 <- cov.wt(cbind(log(d1$w_1_wave1), log(d1$h_pri_wave6)), wt=d1$extri, cor=TRUE)$cor[1,2]
share35_u <- mean(abs(d1$hhc_w6 - 35) < 1e-6); share35_w <- weighted.mean(abs(d1$hhc_w6 - 35) < 1e-6, d1$extri)
cat(sprintf("[D6] corr(log w_1_wave1, log h_pri_wave6) on filtered sample = %.4f (was negative cross-sectionally)\n", corr1))
cat(sprintf("[D5] share at hhc=35 at wave 6: %.1f%% unweighted, %.1f%% weighted\n", 100*share35_u, 100*share35_w))

if (abs(b1["est"]) < 0.05) {
  cat("\n[CHK] HALT — |beta_1| < 0.05 (lagged spec).\n")
  cat(sprintf("  beta_1=%.4f (HC1 se %.4f), n=%d\n", b1["est"], b1["se"], n1))
  cat("  h_pri_wave6 histogram (10 bins):\n"); print(table(cut(d1$h_pri_wave6, breaks=10)))
  cat(sprintf("  share at hhc=35 (wave6): %.1f%% unweighted, %.1f%% weighted\n", 100*share35_u, 100*share35_w))
  stop("Step 4 halted at primary leg: |beta_1| < 0.05. Awaiting user decision.")
}
eta_w_1 <- (1 - sigma)/b1["est"] - sigma

# ── STEP 3: secondary leg (WW, constrained_wave6 = 0) ───────────────────────────
nWW <- sum(wkr$model_state=="WW")
d2 <- wkr |> filter(model_state=="WW", !is.na(constrained_wave6), constrained_wave6==0)
nWW_c0 <- nrow(d2)
d2 <- d2 |> filter(!is.na(w_2_wave1), w_2_wave1>0, !is.na(h_sec_wave6), h_sec_wave6>0,
                   is.finite(age_wave6), is.finite(nbenfind_wave6), !is.na(cell),
                   is.finite(extri), extri>0)
n2 <- nrow(d2)
cat(sprintf("\n[D1] Secondary waterfall: WW=%d -> constrained_w6=0: %d -> complete: %d\n", nWW, nWW_c0, n2))

m2 <- lm(log(h_sec_wave6) ~ log(w_2_wave1) + age_wave6 + I(age_wave6^2) + nbenfind_wave6 + cell,
         data=d2, weights=extri)
eps <- hc1_row(m2, "log(w_2_wave1)"); r2_2 <- summary(m2)$r.squared

d2s <- d2 |> filter(!is.na(w_1_wave1), w_1_wave1>0, !is.na(h_pri_wave6), h_pri_wave6>0)
s_2_bar <- weighted.mean((d2s$w_2_wave1*d2s$h_sec_wave6) /
                         (d2s$w_1_wave1*d2s$h_pri_wave6 + d2s$w_2_wave1*d2s$h_sec_wave6), d2s$extri)
cat(sprintf("[D4] s_2_bar = %.4f (weighted, n=%d)\n", s_2_bar, nrow(d2s)))

if (abs(eps["est"]) < 0.05) {
  cat("\n[CHK] HALT — |epsilon| < 0.05 (lagged spec).\n")
  cat(sprintf("  epsilon=%.4f (HC1 se %.4f), n=%d\n", eps["est"], eps["se"], n2))
  cat("  h_sec_wave6 histogram (10 bins):\n"); print(table(cut(d2$h_sec_wave6, breaks=10)))
  stop("Step 4 halted at secondary leg: |epsilon| < 0.05. Awaiting user decision.")
}
eta_w_2 <- (1 - sigma*s_2_bar)/eps["est"] - sigma*s_2_bar

# ── DIAGNOSTICS ─────────────────────────────────────────────────────────────────
cat("\n[D2] Regression results (lagged: wave-1 wage, wave-6 hours):\n")
cat(sprintf("  Primary   : beta_1  = %.4f (se %.4f, t %.2f, p %.3g)  R2=%.3f  n=%d\n", b1["est"],b1["se"],b1["t"],b1["p"],r2_1,n1))
cat(sprintf("  Secondary : epsilon = %.4f (se %.4f, t %.2f, p %.3g)  R2=%.3f  n=%d\n", eps["est"],eps["se"],eps["t"],eps["p"],r2_2,n2))
cat("\n[D3] Inversion (sigma=0.7):\n")
cat(sprintf("  eta_w_1 = (1-%.1f)/%.4f - %.1f = %.4f\n", sigma, b1["est"], sigma, eta_w_1))
cat(sprintf("  eta_w_2 = (1-%.1f*%.4f)/%.4f - %.1f*%.4f = %.4f\n", sigma, s_2_bar, eps["est"], sigma, s_2_bar, eta_w_2))

out <- list(
  spec = "lagged_wage_wave1_hours_wave6",
  eta_w_1 = list(value=unname(eta_w_1), beta_1_estimate=unname(b1["est"]), beta_1_se=unname(b1["se"]),
                 sample_n=n1, r_squared=r2_1),
  eta_w_2 = list(value=unname(eta_w_2), epsilon_estimate=unname(eps["est"]), epsilon_se=unname(eps["se"]),
                 s_2_bar=unname(s_2_bar), sample_n=n2, r_squared=r2_2),
  sigma_used = sigma
)
jsonlite::write_json(out, file.path(data_dir, "eta_w.json"), auto_unbox=TRUE, na="null", pretty=TRUE, digits=8)
cat("\n[SAVE] eta_w.json written.\n========================================\nStep 4 (lagged) complete.\n========================================\n")
