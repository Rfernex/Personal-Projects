# ======= Step 3: ability distributions by cell =================================
# Fits lognormal distributions by maximum likelihood, separately in each cell:
#   1. primary hourly wage (W and WSE workers), left-truncated at the SMIC
#   2. secondary hourly wage (WW workers)
#   3. correlation rho_12 between primary and secondary wages (WW workers)
#   4. hourly entrepreneurial revenue (SE workers only), left-truncated at 1 euro
#   5. split of the revenue variance into permanent ability and yearly noise
#   6. correlation varrho between wage and entrepreneurial ability (WSE workers)
# Example: if a cell has mu_W = 2.6, the median hourly wage there is exp(2.6) = 13.5 euros.
# All likelihoods use extri weights. Output: ability_params.json
# ==============================================================================

# Project paths (set THESIS_CODE_ROOT or edit Code/paths.R)
if (!exists("CODE_ROOT")) source(file.path(Sys.getenv("THESIS_CODE_ROOT", "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis (Code)/Code"), "paths.R"))
cat("========================================\nStep 3: ability parameters\n========================================\n\n")
if (!require("pacman")) install.packages("pacman")
pacman::p_load(arrow, dplyr, jsonlite)
set.seed(20240101)

data_dir <- file.path(STRUCT_DIR, "Data")
panel <- arrow::read_parquet(file.path(data_dir, "panel_step2_v6.parquet"))
calib <- jsonlite::read_json(file.path(data_dir, "calib_scalars_4state.json"))$calib
kappa <- as.numeric(calib$kappa_vol)   # volatility ratio kappa = 2.5 (Bhandari et al. 2024)

req <- c("individual_id","date","cell","model_state","extri","w_1","w_2",
         "w_1_obs","salsee_gross","revent_cont","h_pri_ann_mean","h_sec_ann_mean","age")
miss <- setdiff(req, names(panel))
if (length(miss) > 0) stop("Step 3 halted — missing column(s): ", paste(miss, collapse=", "))

SMIC <- 10.03; Y_MIN <- 1.0
cells <- levels(panel$cell)

# Numerical gradient and Hessian by central differences
mean_or_na <- function(x){ x<-x[!is.na(x)]; if(!length(x)) NA_real_ else mean(x) }
cdiff_grad <- function(f, x, rel=1e-5){ n<-length(x); g<-numeric(n)
  for(j in 1:n){ h<-rel*max(abs(x[j]),1); xu<-x;xd<-x;xu[j]<-x[j]+h;xd[j]<-x[j]-h
    g[j]<-(f(xu)-f(xd))/(2*h)}; g }
cdiff_hess <- function(f, x, rel=1e-5){ n<-length(x); H<-matrix(0,n,n); h<-rel*pmax(abs(x),1); f0<-f(x)
  for(j in 1:n) for(k in j:n){
    if(j==k){ xu<-x;xd<-x;xu[j]<-x[j]+h[j];xd[j]<-x[j]-h[j]; H[j,j]<-(f(xu)-2*f0+f(xd))/(h[j]^2) }
    else { xpp<-x;xpm<-x;xmp<-x;xmm<-x
      xpp[j]<-x[j]+h[j];xpp[k]<-x[k]+h[k]; xpm[j]<-x[j]+h[j];xpm[k]<-x[k]-h[k]
      xmp[j]<-x[j]-h[j];xmp[k]<-x[k]+h[k]; xmm[j]<-x[j]-h[j];xmm[k]<-x[k]-h[k]
      H[j,k]<-H[k,j]<-(f(xpp)-f(xpm)-f(xmp)+f(xmm))/(4*h[j]*h[k]) } }
  H }
neg_ll_lnorm <- function(par, x, w, trunc){ mu<-par[1]; s<-sqrt(exp(par[2]))
  ll <- dlnorm(x, mu, s, log=TRUE)
  if(!is.na(trunc)) ll <- ll - plnorm(trunc, mu, s, lower.tail=FALSE, log.p=TRUE)
  v <- -sum(w*ll); if(!is.finite(v)) 1e10 else v }
# Lognormal MLE, optionally left-truncated. Fitted in (mu, log sigma^2) so sigma^2 stays positive
fit_lnorm <- function(x, w, trunc=NA){
  fail <- function(conv,pd) list(converged=conv, pd=pd, mu=NA_real_, sigma_sq=NA_real_,
                                 mu_se=NA_real_, sigma_sq_se=NA_real_, loglik=NA_real_)
  if(length(x) < 2) return(fail(FALSE, FALSE))
  w <- w * length(w) / sum(w)   # rescale weights to sum to N so the Hessian gives usable SEs
  lx<-log(x); mu0<-sum(w*lx)/sum(w); s20<-sum(w*(lx-mu0)^2)/sum(w)
  if(!is.finite(s20)||s20<=0) s20<-0.1
  nll<-function(p) neg_ll_lnorm(p,x,w,trunc)
  opt<-tryCatch(optim(c(mu0,log(s20)),nll,gr=function(p)cdiff_grad(nll,p),
                      method="BFGS",control=list(reltol=1e-6)),error=function(e)NULL)
  if(is.null(opt)||opt$convergence!=0) return(fail(FALSE, NA))
  H<-tryCatch(cdiff_hess(nll,opt$par),error=function(e)NULL)
  if(is.null(H)) return(fail(TRUE, FALSE))
  ev<-tryCatch(eigen(H,symmetric=TRUE,only.values=TRUE)$values,error=function(e)NA)
  pd<-all(is.finite(ev))&&all(ev>0)
  if(!pd) return(fail(TRUE, FALSE))
  cov<-solve(H); mu<-opt$par[1]; s2<-exp(opt$par[2])
  list(converged=TRUE,pd=TRUE,mu=mu,sigma_sq=s2,
       mu_se=sqrt(cov[1,1]),sigma_sq_se=s2*sqrt(cov[2,2]),loglik=-opt$value)
}
# Same MLE with sigma^2 held fixed, used for cells where wages bunch at the SMIC
# and the two-parameter fit has no clear optimum
fit_lnorm_fixed_sigma <- function(x, w, trunc, s2_fixed){
  fail <- function(conv,pd) list(converged=conv,pd=pd,mu=NA_real_,sigma_sq=s2_fixed,
                                  mu_se=NA_real_,sigma_sq_se=NA_real_,loglik=NA_real_)
  if(length(x) < 1 || !is.finite(s2_fixed) || s2_fixed<=0) return(fail(FALSE,FALSE))
  w <- w * length(w) / sum(w); s <- sqrt(s2_fixed)
  nllm <- function(p){ mu<-p[1]; ll<-dlnorm(x,mu,s,log=TRUE)
    if(!is.na(trunc)) ll<-ll-plnorm(trunc,mu,s,lower.tail=FALSE,log.p=TRUE)
    v<--sum(w*ll); if(!is.finite(v)) 1e10 else v }
  mu0 <- sum(w*log(x))/sum(w)
  o <- tryCatch(optim(mu0,nllm,gr=function(p)cdiff_grad(nllm,p),method="BFGS",
                      control=list(reltol=1e-6)),error=function(e)NULL)
  if(is.null(o)||o$convergence!=0) return(fail(FALSE,NA))
  h <- cdiff_hess(nllm,o$par)[1,1]
  if(!is.finite(h)||h<=0) return(fail(TRUE,FALSE))
  list(converged=TRUE,pd=TRUE,mu=o$par[1],sigma_sq=s2_fixed,
       mu_se=sqrt(1/h),sigma_sq_se=NA_real_,loglik=-o$value)
}

# One row per worker, with hourly entrepreneurial income y_i for SE and WSE workers
wkr <- panel |>
  group_by(individual_id) |> arrange(date,.by_group=TRUE) |>
  summarise(cell=first(cell), model_state=as.character(first(model_state)),
            w_1=first(w_1), w_2=first(w_2),
            h_pri_ann_mean=first(h_pri_ann_mean), h_sec_ann_mean=first(h_sec_ann_mean),
            salsee_gross_mean=mean_or_na(salsee_gross), revent_cont_mean=mean_or_na(revent_cont),
            salmee_annual_est=first(salmee_annual_est), salsee_annual_est=first(salsee_annual_est),
            age=first(age), extri=first(extri), .groups="drop") |>
  mutate(y_i = dplyr::case_when(
    model_state=="SE"  & is.finite(h_pri_ann_mean) & h_pri_ann_mean > 0 ~ revent_cont_mean / h_pri_ann_mean,
    model_state=="WSE" & is.finite(h_sec_ann_mean) & h_sec_ann_mean > 0 ~ (12*salsee_gross_mean) / h_sec_ann_mean,
    TRUE ~ NA_real_),
    y_i = if_else(is.finite(y_i), y_i, NA_real_))   # zero hours would give Inf

fails <- character(0)

# ======= 1. Primary wage, truncated at the SMIC (10.03 euros/h) ===================
# First pass: two-parameter fit in every cell
s1raw <- lapply(cells, function(ck){
  pop <- wkr |> filter(cell==ck, model_state %in% c("W","WSE"), !is.na(w_1), is.finite(w_1))
  d <- pop |> filter(w_1 >= SMIC)
  list(cell=ck, x=d$w_1, w=d$extri, n_unw=nrow(d), n_w=sum(d$extri),
       thin=nrow(pop)<30, fit=fit_lnorm(d$w_1, d$extri, trunc=SMIC))
})
names(s1raw) <- cells
# A fit is kept if it converged and se(mu) <= 0.5. Cells that fail are those
# where wages pile up at the SMIC and mu runs away.
SE_MAX <- 0.5
sound1 <- function(f) isTRUE(f$converged) && isTRUE(f$pd) &&
                      is.finite(f$mu_se) && f$mu_se <= SE_MAX
# Pooled sigma_W^2 from the good cells
ok1 <- sapply(s1raw, function(s) sound1(s$fit))
pooled_sigma_W_sq <- weighted.mean(sapply(s1raw[ok1], function(s) s$fit$sigma_sq),
                                   w = sapply(s1raw[ok1], function(s) s$n_w))
cat(sprintf("[1] %d/%d cells sound (2-param); pooled sigma_W_sq = %.4f (for fixed-sigma refits).\n",
            sum(ok1), length(cells), pooled_sigma_W_sq))
# Refit the failed cells with sigma_W^2 fixed at the pooled value
step1 <- lapply(cells, function(ck){ s<-s1raw[[ck]]; sig_fixed<-FALSE
  if(!sound1(s$fit)){
    s$fit <- fit_lnorm_fixed_sigma(s$x, s$w, trunc=SMIC, s2_fixed=pooled_sigma_W_sq)
    sig_fixed <- TRUE
    cat(sprintf("    cell %s: unsound 2-param fit -> refit with sigma_W_sq fixed at pooled (mu only).\n", ck))
  }
  if(!isTRUE(s$fit$converged)||!isTRUE(s$fit$pd)) fails <<- c(fails, paste0("Step1 cell ",ck))
  list(cell=ck, mu=s$fit$mu, sigma_sq=s$fit$sigma_sq, mu_se=s$fit$mu_se,
       sigma_sq_se=s$fit$sigma_sq_se, N_unweighted=s$n_unw, N_weighted=s$n_w,
       log_lik=s$fit$loglik, is_thin=s$thin, sigma_fixed=sig_fixed,
       converged=isTRUE(s$fit$converged), pd=isTRUE(s$fit$pd))
})
names(step1) <- cells

# ======= 2. Secondary wage (WW workers, no truncation) ============================
step2 <- lapply(cells, function(ck){
  d <- wkr |> filter(cell==ck, model_state=="WW", !is.na(w_2))
  thin <- nrow(d) < 30
  fit <- fit_lnorm(d$w_2, d$extri, trunc=NA)
  if(!isTRUE(fit$converged)||!isTRUE(fit$pd)) fails <<- c(fails, paste0("Step2 cell ",ck))
  list(cell=ck, mu=fit$mu, sigma_sq=fit$sigma_sq, mu_se=fit$mu_se,
       sigma_sq_se=fit$sigma_sq_se, N_unweighted=nrow(d), N_weighted=sum(d$extri),
       log_lik=fit$loglik, is_thin=thin, converged=isTRUE(fit$converged), pd=isTRUE(fit$pd))
})
names(step2) <- cells

# ======= 3. Correlation rho_12 between log primary and log secondary wage ========
# Correlation of the two wages after removing a cell-specific age profile
pooled_resid_corr <- function(df, v1, v2){
  df$e1<-NA_real_; df$e2<-NA_real_
  for(ck in unique(df$cell)){
    idx<-which(df$cell==ck & is.finite(df[[v1]]) & is.finite(df[[v2]]) &
               is.finite(df$age) & is.finite(df$extri) & df$extri>0)
    if(length(idx)<1) next
    s<-df[idx,]
    df$e1[idx]<-residuals(lm(s[[v1]] ~ s$age + I(s$age^2), weights=s$extri))
    df$e2[idx]<-residuals(lm(s[[v2]] ~ s$age + I(s$age^2), weights=s$extri)) }
  w<-df$extri; e1<-df$e1; e2<-df$e2; ok<-is.finite(e1)&is.finite(e2)&is.finite(w)
  w<-w[ok];e1<-e1[ok];e2<-e2[ok]
  sum(w*e1*e2)/sqrt(sum(w*e1^2)*sum(w*e2^2))
}
ww <- wkr |> filter(model_state=="WW", !is.na(w_1), !is.na(w_2), w_1>0, w_2>0) |>
  transmute(cell=as.character(cell), age, extri, lw1=log(w_1), lw2=log(w_2))
rho_12 <- pooled_resid_corr(ww, "lw1", "lw2")
rho_12_boot <- replicate(200, { i<-sample.int(nrow(ww),nrow(ww),replace=TRUE)
  pooled_resid_corr(ww[i,], "lw1","lw2") })
rho_12_se <- sd(rho_12_boot, na.rm=TRUE)

# ======= 4. Hourly entrepreneurial revenue (SE workers only) ======================
# WSE workers are left out: their business income (salsee) looks like take-home pay
# rather than turnover and sits about one log point above SE revenue. WSE workers
# are assumed to draw from the same distribution as SE workers in their cell.
# Diagnostic of the SE vs WSE gap, kept for the record
ent_diag <- lapply(cells, function(ck){
  se  <- wkr |> filter(cell==ck, model_state=="SE",  !is.na(y_i), y_i>0)
  wse <- wkr |> filter(cell==ck, model_state=="WSE", !is.na(y_i), y_i>0)
  wm<-function(d) if(nrow(d)) sum(d$extri*log(d$y_i))/sum(d$extri) else NA_real_
  wv<-function(d){ if(!nrow(d)) return(NA_real_); m<-wm(d); sum(d$extri*(log(d$y_i)-m)^2)/sum(d$extri) }
  md <- wm(wse)-wm(se)
  list(se_count=nrow(se), wse_count=nrow(wse), se_mean_log_y=wm(se), wse_mean_log_y=wm(wse),
       se_var_log_y=wv(se), wse_var_log_y=wv(wse), mean_diff=md,
       mean_diff_exceeds_threshold = isTRUE(abs(md) > 0.3))
})
names(ent_diag) <- cells

step4 <- lapply(cells, function(ck){
  pop <- wkr |> filter(cell==ck, model_state == "SE", !is.na(y_i), y_i>0)   # SE only
  d <- pop |> filter(y_i >= Y_MIN)
  thin <- nrow(pop) < 30
  fit <- fit_lnorm(d$y_i, d$extri, trunc=Y_MIN)
  if(!isTRUE(fit$converged)||!isTRUE(fit$pd)) fails <<- c(fails, paste0("Step4 cell ",ck))
  list(cell=ck, mu=fit$mu, sigma_total_sq=fit$sigma_sq, mu_se=fit$mu_se,
       sigma_total_sq_se=fit$sigma_sq_se, N_unweighted=nrow(d), N_weighted=sum(d$extri),
       log_lik=fit$loglik, is_thin=thin, converged=isTRUE(fit$converged), pd=isTRUE(fit$pd))
})
names(step4) <- cells

# ======= 5. Split revenue variance into ability and yearly noise =================
# Wage noise: half the mean squared change in log wage between waves 1 and 6
# Example: a change of 0.3 log points gives 0.3^2 / 2 = 0.045
w5 <- panel |> filter(model_state=="W", !is.na(w_1_obs), w_1_obs>0) |>
  group_by(individual_id) |> arrange(date,.by_group=TRUE) |>
  summarise(n=n(), lw_first=log(first(w_1_obs)), lw_last=log(last(w_1_obs)),
            extri=first(extri), .groups="drop") |>
  filter(n>=2) |> mutate(delta = lw_last - lw_first)
obs_sigma <- function(df) sum(df$extri*df$delta^2)/(2*sum(df$extri))
sigma_W_y_obs_sq <- obs_sigma(w5)
sig_obs_boot <- replicate(200, { i<-sample.int(nrow(w5),nrow(w5),replace=TRUE); obs_sigma(w5[i,]) })
sigma_W_y_obs_sq_se <- sd(sig_obs_boot, na.rm=TRUE)
# Entrepreneurial noise = kappa^2 x wage noise
sigma_y_sq <- kappa^2 * sigma_W_y_obs_sq
sigma_y_sq_se <- kappa^2 * sigma_W_y_obs_sq_se
# Permanent ability variance = total variance - noise, per cell
for(ck in cells){
  st <- step4[[ck]]$sigma_total_sq
  sse <- st - sigma_y_sq
  step4[[ck]]$sigma_SE_sq <- sse
  step4[[ck]]$sigma_SE_sq_se <- sqrt(step4[[ck]]$sigma_total_sq_se^2 + sigma_y_sq_se^2)
  if(!is.na(sse) && sse <= 0) fails <<- c(fails, paste0("Step5 sigma_SE_sq<=0 cell ",ck))
}

# ======= 6. Correlation varrho between wage and entrepreneurial ability (WSE) =====
wse6 <- wkr |> filter(model_state=="WSE", !is.na(w_1), w_1>0, !is.na(y_i), y_i>0) |>
  transmute(cell=as.character(cell), age, extri, lw=log(w_1), ly=log(y_i))
varrho <- pooled_resid_corr(wse6, "lw", "ly")
varrho_boot <- replicate(200, { i<-sample.int(nrow(wse6),nrow(wse6),replace=TRUE)
  pooled_resid_corr(wse6[i,], "lw","ly") })
varrho_se <- sd(varrho_boot, na.rm=TRUE)

# ======= Diagnostics ============================================================
cat(sprintf("[D1] Sample sizes: Step1 W+WSE>=SMIC=%d | Step2 WW w2=%d | Step3 WW both=%d | Step4 SE-only y=%d | Step5 W 2-wave=%d | Step6 WSE both=%d\n",
  sum(sapply(step1,function(s)s$N_unweighted)), sum(sapply(step2,function(s)s$N_unweighted)),
  nrow(ww), sum(sapply(step4,function(s)s$N_unweighted)), nrow(w5), nrow(wse6)))

df1 <- do.call(rbind, lapply(step1, function(s) data.frame(cell=s$cell, mu_W=round(s$mu,3),
  sigma_W_sq=round(s$sigma_sq,3), mu_se=round(s$mu_se,4), s2_se=round(s$sigma_sq_se,4),
  N=s$N_unweighted, thin=s$is_thin, sig_fixed=s$sigma_fixed)))
cat("\n[D2a] Step 1 primary wage:\n"); print(df1, row.names=FALSE)
df2 <- do.call(rbind, lapply(step2, function(s) data.frame(cell=s$cell, mu_W2=round(s$mu,3),
  sigma_W2_sq=round(s$sigma_sq,3), mu_se=round(s$mu_se,4), s2_se=round(s$sigma_sq_se,4),
  N=s$N_unweighted, thin=s$is_thin)))
cat("\n[D2b] Step 2 secondary wage:\n"); print(df2, row.names=FALSE)

dfe <- do.call(rbind, lapply(cells, function(ck){ e<-ent_diag[[ck]]
  data.frame(cell=ck, N_SE=e$se_count, N_WSE=e$wse_count, m_SE=round(e$se_mean_log_y,3),
    m_WSE=round(e$wse_mean_log_y,3), diff=round(e$mean_diff,3), flag=e$mean_diff_exceeds_threshold)}))
cat("\n[D3] Step 4.2 SE vs WSE diagnostic:\n"); print(dfe, row.names=FALSE)

df4 <- do.call(rbind, lapply(step4, function(s) data.frame(cell=s$cell, mu_SE=round(s$mu,3),
  sig_tot=round(s$sigma_total_sq,3), sig_tot_se=round(s$sigma_total_sq_se,4),
  sig_SE=round(s$sigma_SE_sq,3), sig_SE_se=round(s$sigma_SE_sq_se,4), thin=s$is_thin)))
cat("\n[D4] Step 4 + 5.3 entrepreneurial:\n"); print(df4, row.names=FALSE)

cat(sprintf("\n[D5] Scalars: rho_12=%.4f (se %.4f, N=%d) | sigma_W_y_obs_sq=%.5f (se %.5f) | sigma_y_sq=%.5f | varrho=%.4f (se %.4f, N=%d)\n",
  rho_12, rho_12_se, nrow(ww), sigma_W_y_obs_sq, sigma_W_y_obs_sq_se, sigma_y_sq, varrho, varrho_se, nrow(wse6)))

cat("\n[D6] Example workers (one per state where available):\n")
ex <- wkr |> filter(!is.na(cell)) |> group_by(model_state) |> slice_sample(n=1) |> ungroup()
for(i in seq_len(nrow(ex))){ r<-ex[i,]; ck<-as.character(r$cell)
  cat(sprintf("  %s | %s | w_1=%s w_2=%s y_i=%s | mu_W=%s mu_W2=%s mu_SE=%s\n",
    r$model_state, ck, ifelse(is.na(r$w_1),"NA",round(r$w_1,2)),
    ifelse(is.na(r$w_2),"NA",round(r$w_2,2)), ifelse(is.na(r$y_i),"NA",round(r$y_i,2)),
    ifelse(is.null(step1[[ck]]$mu),"NA",round(step1[[ck]]$mu,2)),
    ifelse(is.null(step2[[ck]]$mu),"NA",round(step2[[ck]]$mu,2)),
    ifelse(is.null(step4[[ck]]$mu),"NA",round(step4[[ck]]$mu,2)))) }

# Raw correlation of primary and secondary annual earnings among WW workers
wwc <- wkr |>
  filter(model_state=="WW", is.finite(salmee_annual_est), salmee_annual_est>0,
         is.finite(salsee_annual_est), salsee_annual_est>0, is.finite(extri), extri>0)
wcor <- function(a,b,w) cov.wt(cbind(a,b), wt=w, cor=TRUE)$cor[1,2]
r_lvl <- wcor(wwc$salmee_annual_est, wwc$salsee_annual_est, wwc$extri)
r_log <- wcor(log(wwc$salmee_annual_est), log(wwc$salsee_annual_est), wwc$extri)
r_spr <- wcor(rank(wwc$salmee_annual_est), rank(wwc$salsee_annual_est), wwc$extri)
cat(sprintf("\n[D7] WW salmee vs salsee correlation (N=%d, extri-weighted): Pearson(levels)=%.3f  Pearson(logs)=%.3f  Spearman=%.3f\n",
            nrow(wwc), r_lvl, r_log, r_spr))

# ======= Checks (nothing is saved if one fails) ==================================
# Convergence and positive variances were collected in `fails` above
# Entrepreneurial revenue should be more dispersed than wages in most cells
comp <- sapply(cells, function(ck) step4[[ck]]$sigma_total_sq > step1[[ck]]$sigma_sq)
frac_c <- mean(comp, na.rm=TRUE)
cat(sprintf("\n[CHK c] sigma_total_sq > sigma_W_sq in %.1f%% of cells.\n", 100*frac_c))
if(frac_c < 0.90){ cat("  Cells failing (c):\n"); print(cells[!comp]) }
# Correlations must stay strictly inside (-1, 1)
for(nm in c("rho_12","varrho")){ v<-get(nm)
  if(is.na(v) || abs(v)>=0.999) fails <- c(fails, sprintf("(d) %s at/over boundary (%.4f)", nm, v)) }

if(length(fails) > 0){
  cat("\n========================================\nHALT — checkpoint failures:\n  ",
      paste(fails, collapse="\n  "), "\nability_params.json NOT written.\n========================================\n")
  stop("Checkpoint(s) failed: ", paste(head(fails,10), collapse="; "))
}

# ======= Save ability_params.json ================================================
mk <- function(s, extra=character(0)) {
  keep <- c("cell","mu","mu_se","N_unweighted","N_weighted","log_lik","is_thin", extra)
  s[keep]
}
out <- list(
  wage_primary = unname(lapply(step1, function(s) list(cell=s$cell, mu=s$mu, sigma_sq=s$sigma_sq,
    mu_se=s$mu_se, sigma_sq_se=s$sigma_sq_se, N_unweighted=s$N_unweighted,
    N_weighted=s$N_weighted, log_lik=s$log_lik, is_thin=s$is_thin, sigma_fixed=s$sigma_fixed))),
  wage_secondary = unname(lapply(step2, function(s) list(cell=s$cell, mu=s$mu, sigma_sq=s$sigma_sq,
    mu_se=s$mu_se, sigma_sq_se=s$sigma_sq_se, N_unweighted=s$N_unweighted,
    N_weighted=s$N_weighted, log_lik=s$log_lik, is_thin=s$is_thin))),
  entrepreneurial = unname(lapply(cells, function(ck){ s<-step4[[ck]]; e<-ent_diag[[ck]]
    list(cell=ck, mu=s$mu, sigma_total_sq=s$sigma_total_sq, mu_se=s$mu_se,
         sigma_total_sq_se=s$sigma_total_sq_se, se_count=e$se_count, wse_count=e$wse_count,
         se_mean_log_y=e$se_mean_log_y, wse_mean_log_y=e$wse_mean_log_y, mean_diff=e$mean_diff,
         mean_diff_exceeds_threshold=e$mean_diff_exceeds_threshold,
         sigma_SE_sq=s$sigma_SE_sq, sigma_SE_sq_se=s$sigma_SE_sq_se, is_thin=s$is_thin) })),
  scalars = list(rho_12=rho_12, rho_12_se=rho_12_se, rho_12_N=nrow(ww),
    sigma_W_y_obs_sq=sigma_W_y_obs_sq, sigma_W_y_obs_sq_se=sigma_W_y_obs_sq_se,
    sigma_y_sq=sigma_y_sq, varrho=varrho, varrho_se=varrho_se, varrho_N=nrow(wse6))
)
jsonlite::write_json(out, file.path(data_dir, "ability_params.json"),
                     auto_unbox=TRUE, na="null", pretty=TRUE, digits=8)
cat("\n[SAVE] ability_params.json written.\n========================================\nStep 3 complete.\n========================================\n")
