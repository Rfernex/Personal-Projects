# ==== Structural Estimation — Step 7 diagnostic ==============================
# Inspects the converged 4-state theta_hat_real to identify WHY the V^WW corner
# share is 63.9% and m3=0.998. Five diagnostics (A-D mechanisms). NO re-estimation,
# NO model changes — inspection only, at theta_hat with the externally calibrated a.
# Output: step7_diagnostic_v3.json + step7_diagnostic_v3.md.
# =============================================================================
if (!require("pacman")) install.packages("pacman")
pacman::p_load(arrow, dplyr, jsonlite, statmod)

structural_dir <- "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Structural_Estimation_tIR010"
data_dir <- file.path(structural_dir, "Data")
source(file.path(structural_dir, "step6_inner_solver.R"))   # solve_inner (self-test not run when sourced)

need <- function(f){ p<-file.path(data_dir,f); if(!file.exists(p)) stop("HALT — missing input: ",f); p }
# Spec names ability_params_v3.json; the pipeline file is ability_params_v3.json (aliased).
ap_file <- if (file.exists(file.path(data_dir,"ability_params_v3.json"))) "ability_params_v3.json" else "ability_params_v3.json"
hat   <- read_json(need("theta_hat_real_v3.json"))
calib <- read_json(need("calib_scalars_4state.json"))$calib
etaj  <- read_json(need("eta_w_v2.json"))
ap    <- read_json(need(ap_file))
panel <- read_parquet(need("panel_pre_4state.parquet"))
draws <- read_parquet(need("draws_4state_v2.parquet"))

a_cal <- as.numeric(calib$a); sigma <- as.numeric(calib$sigma); om <- 1 - sigma
eta_w_1 <- as.numeric(calib$eta_w_1); w1P50 <- as.numeric(calib$w_1_P50); hmedP50 <- as.numeric(calib$h_med_P50)
th <- lapply(hat$theta_hat, as.numeric)
cat(sprintf("[setup] a=%.4g sigma=%.2f eta_w_1=%.3f w_1_P50=%.3f h_med_P50=%.0f ; ability file=%s\n",
            a_cal, sigma, eta_w_1, w1P50, hmedP50, ap_file))

wq <- function(x,w,p){ ok<-is.finite(x)&is.finite(w)&w>0; x<-x[ok];w<-w[ok]
  if(!length(x))return(NA_real_); o<-order(x);x<-x[o];w<-w[o]; x[which(cumsum(w)>=p*sum(w))[1]] }
wmean <- function(x,w){ ok<-is.finite(x)&is.finite(w)&w>0; sum(x[ok]*w[ok])/sum(w[ok]) }
getmap <- function(lst,key) setNames(sapply(lst,function(e){v<-e[[key]]; if(is.null(v))NA_real_ else as.numeric(v)}),
                                     sapply(lst,function(e) e$cell))

# worker-level frame (first wave) with extri/constrained/cell
wkr <- panel |> group_by(individual_id) |> arrange(date,.by_group=TRUE) |>
  summarise(model_state=as.character(first(model_state)), cell=as.character(first(cell)),
            constrained=first(constrained), extri=first(extri),
            w_1=first(w_1), h_pri=first(h_pri_ann_mean), hhc=first(hhc), .groups="drop")
Wk <- wkr |> filter(model_state=="W")

# =============================================================================
# DIAGNOSTIC 1 — parameters relative to bounds (mechanism A)
# =============================================================================
bounds <- list(gamma=c(.2,2), gamma_MH=c(0,1), phi=c(.1,1), eta_w_2=c(.05,5),
               eta_se=c(.5,3.5), S_L=c(0,200), S_H=c(as.numeric(th$S_L)+50,600), tau=c(0,1))
d1 <- lapply(names(bounds), function(p){ lo<-bounds[[p]][1]; hi<-bounds[[p]][2]; est<-as.numeric(th[[p]])
  pl<-(est-lo)/(hi-lo)*100; pu<-(hi-est)/(hi-lo)*100
  flag<-if(pl<5)"at_lower_bound" else if(pu<5)"at_upper_bound" else "interior"
  list(param=p, lower=lo, estimate=est, upper=hi, pct_from_lower=pl, pct_from_upper=pu, flag=flag) })
names(d1) <- names(bounds)
d1_flagged <- names(bounds)[sapply(d1,function(z)z$flag!="interior")]
cat(sprintf("[Diag1] %s\n", if(length(d1_flagged)) paste(d1_flagged,"at bound") else "all interior"))

# =============================================================================
# DIAGNOSTIC 2 — secondary wage draws relative to primary (mechanism B)
# =============================================================================
muW_m  <- getmap(ap$wage_primary,"mu"); muW2_m <- getmap(ap$wage_secondary,"mu")
dW <- draws |> filter(as.character(model_state)=="W") |>
  transmute(individual_id, cell=as.character(cell), w1=exp(log_aW), w2=exp(log_aW2), ratio=exp(log_aW2-log_aW)) |>
  left_join(Wk |> select(individual_id, extri), by="individual_id")
ov <- c(mean=wmean(dW$ratio,dW$extri), median=wq(dW$ratio,dW$extri,.5),
        p25=wq(dW$ratio,dW$extri,.25), p75=wq(dW$ratio,dW$extri,.75))
w2_med_level <- wq(dW$w2, dW$extri, .5)
d2_cell <- dW |> group_by(cell) |>
  summarise(n_workers=n_distinct(individual_id), median_ratio=wq(ratio,extri,.5),
            p25_ratio=wq(ratio,extri,.25), p75_ratio=wq(ratio,extri,.75), .groups="drop") |>
  mutate(mle_ratio = exp(muW2_m[cell]-muW_m[cell]),
         flag = dplyr::case_when(median_ratio>1 ~ "exceeds_w1", median_ratio>0.8 ~ "high", TRUE ~ "ok")) |>
  arrange(desc(median_ratio))
focus_cells <- c("55-64|low|M","55-64|mid|M","55-64|high|M",grep("high",d2_cell$cell,value=TRUE))
cat(sprintf("[Diag2] median w2/w1 = %.2f ; high cells = %d\n", ov["median"], sum(d2_cell$flag!="ok")))

# =============================================================================
# DIAGNOSTIC 3 — constrained share among W workers (mechanism C)
# =============================================================================
d3_overall <- wmean(as.numeric(Wk$constrained==1), Wk$extri)
d3_cell <- Wk |> group_by(cell) |>
  summarise(n_W=n(), share=wmean(as.numeric(constrained==1), extri), .groups="drop") |> arrange(desc(share))
Wc <- Wk |> filter(constrained==1)
d3_hpri <- c(p25=wq(Wc$h_pri,Wc$extri,.25), p50=wq(Wc$h_pri,Wc$extri,.5), p75=wq(Wc$h_pri,Wc$extri,.75))
d3_hhc_hist <- as.list(round(quantile(Wc$hhc, c(.1,.25,.5,.75,.9), na.rm=TRUE),1))
cat(sprintf("[Diag3] constrained share = %.1f%%\n", 100*d3_overall))

# =============================================================================
# DIAGNOSTIC 4 — V_j, P_j at theta_hat for 100 sampled W workers (mechanism D)
# =============================================================================
gh <- statmod::gauss.quad(9,"hermite")
s2y <- as.numeric(ap$scalars$sigma_y_sq)
ext <- list(sigma=sigma, eta_w_1=eta_w_1, sigma_y_sq=s2y, T=as.numeric(calib$T),
            underline_h=as.numeric(calib$underline_h), a=a_cal, gh_z=gh$nodes, gh_w=gh$weights)
set.seed(20260610)
samp_ids <- sample(Wk$individual_id, 100, prob=Wk$extri)
dat4 <- draws |> filter(individual_id %in% samp_ids)
res4 <- solve_inner(th, dat4, ext); o4 <- res4$out
o4$constrained <- dat4$constrained
qd <- function(x) c(median=median(x,na.rm=TRUE), p25=quantile(x,.25,na.rm=TRUE,names=FALSE), p75=quantile(x,.75,na.rm=TRUE,names=FALSE))
d4 <- list(
  n_sampled_workers=100, n_evaluations=nrow(o4),
  V_W=qd(o4$V_W), V_WW=qd(o4$V_WW), V_WSE=qd(o4$V_WSE), V_SE=qd(o4$V_SE),
  median_V_WW_minus_V_W = median(o4$V_WW-o4$V_W, na.rm=TRUE),
  median_V_WSE_minus_V_W= median(o4$V_WSE-o4$V_W, na.rm=TRUE),
  median_V_SE_minus_V_W = median(o4$V_SE-o4$V_W, na.rm=TRUE),
  P_W=qd(o4$P_W), P_WW=qd(o4$P_WW), P_WSE=qd(o4$P_WSE), P_SE=qd(o4$P_SE),
  median_h_w2_in_WW = median(o4$h_w2_in_WW, na.rm=TRUE),
  median_h_w1_in_WW_constrained   = median(o4$h_w1_in_WW[o4$constrained==1], na.rm=TRUE),
  median_h_w1_in_WW_unconstrained = median(o4$h_w1_in_WW[o4$constrained==0], na.rm=TRUE),
  share_corner_in_WW = mean(o4$regime_WW_solver=="corner", na.rm=TRUE))
cat(sprintf("[Diag4] median V_WW - V_W = %.2f utils ; P_WW median = %.2f ; corner = %.1f%%\n",
            d4$median_V_WW_minus_V_W, d4$P_WW["median"], 100*d4$share_corner_in_WW))

# =============================================================================
# DIAGNOSTIC 5 — disutility decomposition for hypothetical workers (mechanism D)
# =============================================================================
ew1 <- eta_w_1; ew2 <- as.numeric(th$eta_w_2); gMH <- as.numeric(th$gamma_MH)
psi <- function(h,eta) a_cal*h^(1+eta)/(1+eta)
uu  <- function(c) c^om/om
decomp <- function(w1,h1,w2,h2,constr){
  pW1<-psi(h1,ew1); pW2<-psi(h2,ew2); pW2m<-(1+gMH)*pW2
  cW<-w1*h1; cWW<-w1*h1+w2*h2; uW<-uu(cW); uWW<-uu(cWW)
  list(w_1=w1,h_w1=h1,w_2=w2,h_w2=h2,constrained=constr,a=a_cal,
       psi_W1=pW1, psi_W2=pW2, psi_W2_mh=pW2m, u_c_W=uW, u_c_WW=uWW,
       gain_consumption=uWW-uW, cost_secondary=pW2m, net_WW_minus_W=(uWW-pW1-pW2m)-(uW-pW1),
       V_W=uW-pW1, V_WW=uWW-pW1-pW2m) }
w1P75 <- wq(Wk$w_1, Wk$extri, .75)
d5 <- list(median_worker     = decomp(w1P50,  hmedP50, w2_med_level, 200, 0),
           p75_wage_worker   = decomp(w1P75,  hmedP50, w2_med_level, 200, 0),
           constrained_worker= decomp(w1P50,  1820,    w2_med_level, 200, 1))
ratio5 <- d5$median_worker$gain_consumption / d5$median_worker$cost_secondary
cat(sprintf("[Diag5] gain_consumption / cost_secondary = %.2f (>>1 means scale problem)\n", ratio5))

# =============================================================================
# SAVE JSON
# =============================================================================
out <- list(
  note = sprintf("ability params read from %s (spec named ability_params_v3.json)", ap_file),
  calibration = list(a=a_cal, w_1_P50=w1P50, h_med_P50=hmedP50, sigma=sigma, eta_w_1=eta_w_1),
  diag_1_bounds = unname(d1),
  diag_2_w2_ratios = list(overall=as.list(ov), w2_median_level=w2_med_level,
                          by_cell=lapply(seq_len(nrow(d2_cell)), function(i) as.list(d2_cell[i,]))),
  diag_3_constrained = list(overall_share=d3_overall,
                            constrained_h_pri=as.list(d3_hpri), constrained_hhc_quantiles=d3_hhc_hist,
                            by_cell=lapply(seq_len(nrow(d3_cell)), function(i) as.list(d3_cell[i,]))),
  diag_4_V_at_theta_hat = d4,
  diag_5_decomposition = d5)
write_json(out, file.path(data_dir,"step7_diagnostic_v3.json"), auto_unbox=TRUE, na="null", pretty=TRUE, digits=6)

# =============================================================================
# SAVE MARKDOWN
# =============================================================================
L <- c()
ad <- function(...) L <<- c(L, sprintf(...))
ad("# Step 7 diagnostic — why corner V^WW = 63.9%%, m3 = 0.998\n")
ad("Inspection at the converged 4-state `theta_hat_real` (no re-estimation). Ability params from `%s`.\n", ap_file)
ad("Calibration: a = %.4g, sigma = %.2f, eta_w_1 = %.3f, w_1_P50 = %.3f, h_med_P50 = %.0f\n", a_cal,sigma,eta_w_1,w1P50,hmedP50)

ad("\n## Diagnostic 1 — parameters vs bounds (mechanism A: gamma_MH at bound?)\n")
ad("| param | lower | estimate | upper | %% from lower | %% from upper | flag |")
ad("|---|---|---|---|---|---|---|")
for(p in names(d1)) ad("| %s | %.4g | %.5g | %.4g | %.1f | %.1f | %s |",
  p,d1[[p]]$lower,d1[[p]]$estimate,d1[[p]]$upper,d1[[p]]$pct_from_lower,d1[[p]]$pct_from_upper,d1[[p]]$flag)
ad("\n*Interpretation:* %s. %s\n",
   if(length(d1_flagged)) paste(d1_flagged,collapse=", ") else "all 8 parameters interior",
   if("gamma_MH" %in% d1_flagged) "gamma_MH IS at its upper bound -> the GMM cannot penalise WW enough (mechanism A active)." else "gamma_MH is NOT at its bound, so mechanism A (cannot penalise WW enough) is not the binding constraint.")

ad("\n## Diagnostic 2 — secondary vs primary wage draws (mechanism B)\n")
ad("Overall (extri-weighted) w2/w1 ratio: mean=%.3f median=%.3f p25=%.3f p75=%.3f ; median w2 level=%.2f\n",
   ov["mean"],ov["median"],ov["p25"],ov["p75"],w2_med_level)
ad("\n| cell | n | median w2/w1 | p25 | p75 | MLE ratio | flag |")
ad("|---|---|---|---|---|---|---|")
for(i in seq_len(nrow(d2_cell))) with(d2_cell[i,],
  ad("| %s | %d | %.3f | %.3f | %.3f | %.3f | %s |", cell,n_workers,median_ratio,p25_ratio,p75_ratio,mle_ratio,flag))
ad("\n*Interpretation:* %d of %d cells have median w2/w1 > 0.8. %s\n", sum(d2_cell$flag!="ok"), nrow(d2_cell),
   if(any(d2_cell$flag=="exceeds_w1")) "Some cells have w2 exceeding w1 (selection inflation in the secondary-wage MLE)." else "No cell has median w2 exceeding w1.")

ad("\n## Diagnostic 3 — constrained share among W workers (mechanism C)\n")
ad("Overall extri-weighted constrained share among W: **%.1f%%**\n", 100*d3_overall)
ad("Constrained-W primary hours: p25=%.0f p50=%.0f p75=%.0f ; hhc quantiles (10/25/50/75/90): %s\n",
   d3_hpri["p25"],d3_hpri["p50"],d3_hpri["p75"], paste(unlist(d3_hhc_hist),collapse="/"))
ad("\n| cell | n_W | constrained share |")
ad("|---|---|---|")
for(i in seq_len(nrow(d3_cell))) with(d3_cell[i,], ad("| %s | %d | %.3f |", cell,n_W,share))
ad("\n*Interpretation:* %s\n", if(d3_overall>0.5) "constrained share > 50%% -> mechanism C is strongly in play: constrained W workers can only expand labour supply via a second job." else "constrained share <= 50%%, so mechanism C alone does not explain the WW flood.")

ad("\n## Diagnostic 4 — V_j and P_j at theta_hat (100 W workers, mechanism D)\n")
ad("| quantity | median | p25 | p75 |")
ad("|---|---|---|---|")
for(v in c("V_W","V_WW","V_WSE","V_SE","P_W","P_WW","P_WSE","P_SE")) ad("| %s | %.4g | %.4g | %.4g |", v, d4[[v]]["median"], d4[[v]]["p25"], d4[[v]]["p75"])
ad("| V_WW - V_W | %.4g | | |", d4$median_V_WW_minus_V_W)
ad("| V_WSE - V_W | %.4g | | |", d4$median_V_WSE_minus_V_W)
ad("| V_SE - V_W | %.4g | | |", d4$median_V_SE_minus_V_W)
ad("| h_w2 in WW | %.0f | | |", d4$median_h_w2_in_WW)
ad("| h_w1 in WW (constrained) | %.0f | | |", d4$median_h_w1_in_WW_constrained)
ad("| h_w1 in WW (unconstrained) | %.0f | | |", d4$median_h_w1_in_WW_unconstrained)
ad("| corner share in WW | %.3f | | |", d4$share_corner_in_WW)
ad("\n*Interpretation:* median V_WW - V_W = %.2f utils with P_WW median = %.2f. %s\n",
   d4$median_V_WW_minus_V_W, d4$P_WW["median"],
   if(d4$median_V_WW_minus_V_W>5) "WW dominates W deterministically (gap > 5 utils) -> the model cannot keep workers in W." else if(abs(d4$median_V_WW_minus_V_W)<1) "gap near zero -> logit mixes states almost randomly." else "gap in the 1-5 util range.")

ad("\n## Diagnostic 5 — disutility decomposition (mechanism D, the scale test)\n")
for(nm in names(d5)){ z<-d5[[nm]]
  ad("\n**%s** (w_1=%.2f, h_w1=%.0f, w_2=%.2f, h_w2=%.0f, constrained=%d):\n", nm,z$w_1,z$h_w1,z$w_2,z$h_w2,z$constrained)
  ad("| component | utils |"); ad("|---|---|")
  ad("| a | %.4g |", z$a)
  ad("| psi_W1(h_w1) | %.4g |", z$psi_W1)
  ad("| psi_W2(h_w2) | %.4g |", z$psi_W2)
  ad("| (1+gamma_MH)*psi_W2 | %.4g |", z$psi_W2_mh)
  ad("| u(c_W) | %.4g |", z$u_c_W)
  ad("| u(c_WW) | %.4g |", z$u_c_WW)
  ad("| gain_consumption | %.4g |", z$gain_consumption)
  ad("| cost_secondary | %.4g |", z$cost_secondary)
  ad("| net (WW - W) | %.4g |", z$net_WW_minus_W) }
ad("\n*Interpretation:* for the median worker gain_consumption / cost_secondary = **%.2f**. %s\n", ratio5,
   if(ratio5>1) "gain >> cost -> adding a second activity is nearly free in utility terms: THE smoking gun for the disutility-scale problem." else "gain does not exceed cost, so side hours are not free.")

ad("\n## Five-line summary\n")
ad("- Diag 1: %s", if(length(d1_flagged)) paste(d1_flagged,"at bound") else "all interior")
ad("- Diag 2: median w2/w1 = %.2f; high cells = %d", ov["median"], sum(d2_cell$flag!="ok"))
ad("- Diag 3: constrained share = %.0f%%", 100*d3_overall)
ad("- Diag 4: median V_WW - V_W = %.1f utils; P_WW median = %.2f", d4$median_V_WW_minus_V_W, d4$P_WW["median"])
ad("- Diag 5: gain_consumption / cost_secondary = %.2f (>>1 means scale problem)", ratio5)
writeLines(L, file.path(data_dir,"step7_diagnostic_v3.md"))

cat("\n========== 5-LINE SUMMARY ==========\n")
cat(sprintf("Diag 1: %s\n", if(length(d1_flagged)) paste(d1_flagged,"at bound") else "all interior"))
cat(sprintf("Diag 2: median w_2/w_1 = %.2f; high cells = %d\n", ov["median"], sum(d2_cell$flag!="ok")))
cat(sprintf("Diag 3: constrained share = %.0f%%\n", 100*d3_overall))
cat(sprintf("Diag 4: median V_WW - V_W = %.1f utils; P_WW median = %.2f\n", d4$median_V_WW_minus_V_W, d4$P_WW["median"]))
cat(sprintf("Diag 5: gain_consumption / cost_secondary = %.2f (>>1 means scale problem)\n", ratio5))
cat("[SAVE] step7_diagnostic_v3.json + step7_diagnostic_v3.md written.\n")
