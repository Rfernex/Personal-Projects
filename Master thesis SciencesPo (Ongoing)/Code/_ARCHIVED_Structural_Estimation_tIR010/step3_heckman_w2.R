# ==== Structural Estimation — Step 3.2 patch: Heckman correction on W2 MLE ====
# The naive secondary-wage MLE (mu_W2_k) is estimated on observed WW second jobs,
# which are positively selected (a worker holds a 2nd job only if the offered w_2
# clears the disutility threshold). This biases mu_W2_k upward. We apply a two-step
# Heckman (1979): a probit selection eq. (WW vs W) with `constrained` as the
# exclusion restriction, then a bias-corrected wage eq. with the inverse Mills ratio.
# Output: ability_params_v3.json + draws regenerated downstream (step5).
# =============================================================================
if (!require("pacman")) install.packages("pacman")
pacman::p_load(arrow, dplyr, jsonlite, sandwich, lmtest)

structural_dir <- "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Structural_Estimation_tIR010"
data_dir <- file.path(structural_dir, "Data")
parquet_path <- "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Data (CONFIDENTIAL)/EEmploi_2002_2013/eec2010_2024.parquet"
cat("========================================\nStep 3.2 patch: Heckman selection correction on W2\n========================================\n\n")

panel <- read_parquet(file.path(data_dir, "panel_pre_4state.parquet"))
ap    <- read_json(file.path(data_dir, "ability_params.json"))   # = v2 (sigma-pooled W)

# ── worker frame at first modal wave (demographics + W2 outcome) ────────────────
wkr <- panel |> group_by(individual_id) |> arrange(date, .by_group=TRUE) |>
  summarise(date1=first(date),
            model_state=as.character(first(model_state)), cell=as.character(first(cell)),
            age=first(age), nbenfind=first(nbenfind), constrained=first(constrained),
            extri=first(extri), w_2=first(w_2), h_sec=first(h_sec_ann_mean), .groups="drop") |>
  mutate(age2=age^2, child=pmin(nbenfind, 5), WW=as.integer(model_state=="WW"))

# selection sample = W u WW ; require complete demographics (no silent imputation)
sel0 <- wkr |> filter(model_state %in% c("W","WW"))
sel  <- sel0 |> filter(!is.na(age), !is.na(child), !is.na(cell), !is.na(constrained), !is.na(extri), extri>0)
n_drop <- nrow(sel0) - nrow(sel)
cat(sprintf("[1.1] selection sample: %s (W u WW); dropped %s for missing demographics.\n",
            format(nrow(sel),big.mark=","), format(n_drop,big.mark=",")))
sel$cell <- factor(sel$cell)
# outcome sample = WW with valid secondary wage
out_ok <- sel$model_state=="WW" & is.finite(sel$w_2) & sel$w_2>0 & is.finite(sel$h_sec) & sel$h_sec>0

# normalise weights so SEs reflect sample size (not population total)
wnorm <- function(w) w * length(w) / sum(w)

# =============================================================================
# PATCH 1.2 — probit selection equation (PRIMARY: `constrained` exclusion)
# =============================================================================
sel$wsel <- wnorm(sel$extri)
probit <- glm(WW ~ age + age2 + child + cell + constrained, data=sel,
              family=binomial(link="probit"), weights=wsel)
ct <- lmtest::coeftest(probit, vcov.=sandwich::vcovHC(probit, type="HC1"))
a_constr <- ct["constrained", ]
cat(sprintf("[1.2] probit coef on `constrained`: %.4f (SE %.4f, t=%.2f)\n",
            a_constr["Estimate"], a_constr["Std. Error"], a_constr["z value"]))
if (abs(a_constr["z value"]) < 2)
  stop("[CHK a] HALT — exclusion `constrained` weak (|t|<2); Heckman unstable.")

sel$z   <- predict(probit, type="link")
sel$IMR <- dnorm(sel$z) / pnorm(sel$z)

# =============================================================================
# PATCH 1.3 — bias-corrected wage equation (OLS + IMR) on the outcome sample
# =============================================================================
od <- sel[out_ok, ]; od$wout <- wnorm(od$extri)
ols <- lm(log(w_2) ~ age + age2 + child + cell + IMR, data=od, weights=wout)
ols_ct <- lmtest::coeftest(ols, vcov.=sandwich::vcovHC(ols, type="HC1"))
lam <- ols_ct["IMR", ]
cat(sprintf("[1.3] IMR coef lambda_hat = %.4f (SE %.4f, t=%.2f)  -> %s selection\n",
            lam["Estimate"], lam["Std. Error"], lam["t value"],
            ifelse(lam["Estimate"]>0,"POSITIVE",ifelse(lam["Estimate"]<0,"NEGATIVE","NO"))))
if (lam["Estimate"] < 0 && abs(lam["t value"]) >= 2)
  stop("[CHK c] HALT — lambda_hat negative & significant (unexpected negative selection); surface.")

# =============================================================================
# PATCH 1.4 — recover bias-corrected per-cell mu_W2 (cell means on SELECTION sample)
# =============================================================================
cell_means <- sel |> group_by(cell) |>
  summarise(age=weighted.mean(age,extri), age2=weighted.mean(age2,extri),
            child=weighted.mean(child,extri), n_sel=n(), extri_tot=sum(extri), .groups="drop") |>
  mutate(IMR=0)   # unconditional mean -> no IMR term
cell_means <- as.data.frame(cell_means)
cell_means$mu_W2_corrected <- predict(ols, newdata=cell_means)

# per-cell residual variance from the corrected OLS (sigma_u_sq)
od$resid <- residuals(ols)
cell_var <- od |> group_by(cell) |>
  summarise(n_out=n(), sigma_W2_sq_corrected=mean(resid^2), .groups="drop")

# thin-cell flag (checkpoint b: <15 outcome workers -> flag, not halt; pooled FE)
thin <- cell_var |> filter(n_out < 15)
if (nrow(thin)) cat(sprintf("[CHK b] FLAGGED (%d cells <15 outcome workers, pooled-FE handles): %s\n",
                            nrow(thin), paste(thin$cell, collapse=", ")))

# observed (naive) per-cell mu/sigma from ability_params (wage_secondary)
getf <- function(lst,k) setNames(sapply(lst,function(e){v<-e[[k]]; if(is.null(v))NA_real_ else as.numeric(v)}),
                                 sapply(lst,function(e) e$cell))
muW2_obs  <- getf(ap$wage_secondary,"mu"); s2W2_obs <- getf(ap$wage_secondary,"sigma_sq")

corr <- cell_means |> select(cell, mu_W2_corrected, n_sel, extri_tot) |>
  left_join(cell_var, by="cell") |>
  mutate(cell=as.character(cell),
         mu_W2_observed = muW2_obs[cell], sigma_W2_sq_observed = s2W2_obs[cell],
         delta = mu_W2_observed - mu_W2_corrected)

# =============================================================================
# PATCH 1.5 — robustness: spouse-employment exclusion (reference persons only)
# =============================================================================
heck_spouse <- tryCatch({
  hh <- open_dataset(parquet_path) |>
    select(ident, noi, annee, trim, lien, acteu6prmcj) |> collect() |>
    mutate(individual_id=paste0(ident,"_",noi),
           date=as.Date(paste0(annee,"-",(trim-1)*3+1,"-01"))) |>
    select(individual_id, date, lien, acteu6prmcj)
  s2 <- sel |> left_join(hh, by=c("individual_id"="individual_id","date1"="date")) |>
    filter(!is.na(lien), lien==1) |>                                  # household reference person
    mutate(spouse_employed = as.integer(!is.na(acteu6prmcj) & acteu6prmcj %in% c(1,2)))
  s2$wsel <- wnorm(s2$extri); s2$cell <- droplevels(s2$cell)
  run_spec <- function(form){
    pb <- glm(form, data=s2, family=binomial(link="probit"), weights=wsel)
    s2$z<-predict(pb,type="link"); s2$IMR<-dnorm(s2$z)/pnorm(s2$z)
    o2 <- s2[s2$model_state=="WW" & is.finite(s2$w_2) & s2$w_2>0,]; o2$wout<-wnorm(o2$extri)
    lo <- lm(log(w_2)~age+age2+child+cell+IMR, data=o2, weights=wout)
    lc <- lmtest::coeftest(lo, vcov.=sandwich::vcovHC(lo,type="HC1"))["IMR",]
    list(lambda=unname(lc["Estimate"]), se=unname(lc["Std. Error"]), t=unname(lc["t value"]),
         mu=setNames(predict(lo,newdata=cell_means[cell_means$cell %in% levels(s2$cell),]),
                     cell_means$cell[cell_means$cell %in% levels(s2$cell)])) }
  list(n_ref=nrow(s2),
       spouse_only = run_spec(WW ~ age+age2+child+cell+spouse_employed),
       spouse_constr = run_spec(WW ~ age+age2+child+cell+spouse_employed+constrained))
}, error=function(e){ cat(sprintf("[1.5] spouse robustness skipped: %s\n", conditionMessage(e))); NULL })

if (!is.null(heck_spouse)) {
  ls <- heck_spouse$spouse_only$lambda
  cat(sprintf("[1.5] robustness: lambda(constrained)=%.3f vs lambda(spouse-only)=%.3f vs lambda(spouse+constr)=%.3f\n",
              lam["Estimate"], ls, heck_spouse$spouse_constr$lambda))
  agree <- sign(ls)==sign(lam["Estimate"]) && (abs(ls)/abs(lam["Estimate"]) > 0.5) && (abs(ls)/abs(lam["Estimate"]) < 2)
  cat(sprintf("       sign agreement & within 2x: %s\n", if(agree) "YES (robust)" else "NO -> surface for inspection"))
}

# =============================================================================
# DIAGNOSTICS
# =============================================================================
mean_corr <- weighted.mean(corr$delta, corr$extri_tot)
med_ratio <- median(corr$mu_W2_corrected / corr$mu_W2_observed, na.rm=TRUE)
frac_lower <- mean(corr$mu_W2_corrected < corr$mu_W2_observed, na.rm=TRUE)
cat(sprintf("\n[D] mean bias correction (obs-corr, n-weighted) = %.4f (expect >0)\n", mean_corr))
cat(sprintf("[D] median corrected/observed mu_W2 = %.4f (expect <1)\n", med_ratio))
cat(sprintf("[D] cells with corrected < observed: %.0f%% (checkpoint d: >=80%%)\n", 100*frac_lower))
cat("[D] per-cell mu_W2 (observed -> corrected, delta):\n")
print(as.data.frame(corr |> transmute(cell, observed=round(mu_W2_observed,3),
      corrected=round(mu_W2_corrected,3), delta=round(delta,3), n_out)) , row.names=FALSE)

# =============================================================================
# CHECKPOINTS
# =============================================================================
fails <- character(0)
if (abs(a_constr["z value"]) < 2)        fails <- c(fails,"(a) constrained |t|<2")
if (lam["Estimate"] < 0 && abs(lam["t value"])>=2) fails <- c(fails,"(c) lambda<0 significant")
if (frac_lower < 0.80)                   fails <- c(fails,"(d) <80% cells corrected below observed")
if (length(fails)) stop("HALT — checkpoints failed: ", paste(fails, collapse="; "))
cat("\n[CHK] (a) exclusion strong  (c) lambda>=0  (d) corrected<observed in >=80% cells  PASS\n")

# =============================================================================
# PATCH 1.6 — write ability_params_v3.json (preserve v2)
# =============================================================================
if (!file.exists(file.path(data_dir,"ability_params_v2.json")))
  file.copy(file.path(data_dir,"ability_params.json"), file.path(data_dir,"ability_params_v2.json"))
corr_mu <- setNames(corr$mu_W2_corrected, corr$cell); corr_s2 <- setNames(corr$sigma_W2_sq_corrected, corr$cell)
ap_v3 <- ap
ap_v3$wage_secondary <- lapply(ap$wage_secondary, function(e){ k<-e$cell
  e$mu_observed       <- e$mu;        e$sigma_sq_observed <- e$sigma_sq
  e$mu_corrected      <- unname(corr_mu[k]); e$sigma_sq_corrected <- unname(corr_s2[k])
  e })
ap_v3$heckman_W2 <- list(
  exclusion="constrained",
  probit_constrained=list(coef=unname(a_constr["Estimate"]), se=unname(a_constr["Std. Error"]), t=unname(a_constr["z value"])),
  lambda_hat=list(coef=unname(lam["Estimate"]), se=unname(lam["Std. Error"]), t=unname(lam["t value"])),
  mean_bias_correction=mean_corr, median_corrected_over_observed=med_ratio,
  frac_cells_corrected_lower=frac_lower, thin_cells_flagged=thin$cell,
  robustness=if(is.null(heck_spouse)) "skipped" else list(
    n_reference_persons=heck_spouse$n_ref,
    lambda_spouse_only=heck_spouse$spouse_only$lambda, lambda_spouse_only_se=heck_spouse$spouse_only$se,
    lambda_spouse_constrained=heck_spouse$spouse_constr$lambda,
    note="spouse_employed = acteu6prmcj in {1,2}; reference persons (lien==1)"))
write_json(ap_v3, file.path(data_dir,"ability_params_v3.json"), auto_unbox=TRUE, na="null", pretty=TRUE, digits=8)
cat("\n[SAVE] ability_params_v3.json written (ability_params_v2.json preserved).\n")
cat("========================================\nStep 3.2 Heckman patch complete.\n========================================\n")
