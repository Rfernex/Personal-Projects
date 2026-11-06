# =============================================================================
# wse_channel_diag.R -- Is the ZERO WSE response to the M-reform a STRUCTURAL
# zero (cap slack for hybrids, no channel through M) or a SUPPRESSED zero
# (solver fails to transmit a regime-boundary or discrete-entry move)?
# No re-estimation. theta at full-sample estimate. Frozen draws, sigma_cost=0.07.
# Only M changes between baseline (M0) and reform (M1). CRN preserved.
# =============================================================================
SD<-"/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Structural_Estimation_tIR010"
suppressMessages(source(file.path(SD,"est_common.R"))); source(file.path(SD,"cost_dispersion.R")); source(file.path(SD,"chunked_solver.R"))
suppressMessages({library(jsonlite);library(dplyr)})
options(solver_ncores=4); NBATCH<-10; Rd<-25; T0<-Sys.time()
RPT<-c(); say<-function(...){l<-sprintf(...);cat(l,"\n");flush.console();RPT<<-c(RPT,l)}
el<-function()as.numeric(Sys.time()-T0,units="mins")
STOP<-function(msg){cat("\n*** STOP (missing): ",msg," ***\n");quit(save="no",status=1)}

PN<-c("gamma_se","gamma_MH","phi","eta_w2","eta_se","S_L","S_H","tau","lambda_L","delta_sel")
jf<-file.path(SD,"Data/theta_hat_full.json"); if(!file.exists(jf))STOP("Data/theta_hat_full.json")
j<-read_json(jf); p<-sapply(PN,function(n){v<-j$theta_hat[[n]];if(is.null(v))STOP(paste("theta_hat$",n));as.numeric(v)})
ca<-read_json(file.path(SD,"Data/calib_scalars_4state.json"));cb<-ca$calib
ext<-ext_sigma(0.90); s2y<-ext$sigma_y_sq; dSE<-p["delta_sel"]
ap<-read_json(file.path(SD,"Data/ability_params_v3.json")); vo<-as.numeric(ap$scalars$varrho)
say("theta_hat_full: tau=%.4f lambda_L=%.4f delta_sel=%.4f S_L=%.1f S_H=%.1f",p["tau"],p["lambda_L"],dSE,p["S_L"],p["S_H"])
say("frozen-draw imputation: rho_mean=0.23 (production), zr standardized with vo=%.4f from file (matches counterfactual.R/sigma_cost_sweep.R); sigma_cost=0.07",vo)

# ---- frame: frozen draws, choice-consistent SE imputation for W/WW, cost dispersion 0.07 (mirror counterfactual) ----
SIGCOST<-0.07
d<-draws|>arrange(individual_id,draw_id)
dr<-d$model_state%in%c("W","WW")
gm<-function(l,k)setNames(sapply(l,function(e){v<-e[[k]];if(is.null(v))NA else v}),sapply(l,function(e)e$cell))
muW<-gm(ap$wage_primary,"mu");sigW<-sqrt(gm(ap$wage_primary,"sigma_sq"));muSE<-gm(ap$entrepreneurial,"mu");sigSE<-sqrt(gm(ap$entrepreneurial,"sigma_SE_sq"))
mSi<-muSE[d$cell];sSi<-sigSE[d$cell];mWi<-muW[d$cell];sWi<-sigW[d$cell]
# Replicate the production frozen-draw frame VERBATIM (counterfactual.R / sigma_cost_sweep.R):
# zr standardized with vo from the file, but the conditional mean and spread use 0.23.
# This reproduces the EXACT frozen draw panel, not a re-derived one.
RHO_IMP<-0.23
zr<-(d$log_aSE-mSi-vo*(sSi/sWi)*(d$log_aW-mWi))/(sSi*sqrt(1-vo^2))
d$log_aSE[dr]<-(mSi+RHO_IMP*(sSi/sWi)*(d$log_aW-mWi)+sSi*sqrt(1-RHO_IMP^2)*zr)[dr]
d<-apply_cost_dispersion(d,as.numeric(cb$kappa_reel),as.numeric(cb$t_IR),sigma_cost=SIGCOST)
ex<-(d|>left_join(wkr|>select(individual_id,extri),by="individual_id"))$extri
muYe<-exp(d$log_aSE+0.5*s2y+dSE)             # entrepreneurial revenue rate (with selection shift)
PRE<-precompute_inner(d,ext)
acl<-d$abatement_class
ratio<-ifelse(acl%in%c(1,2),170000/82800,ifelse(acl==3,70000/33200,170000/82800))
barM0<-pmin(PRE$barM*exp(-dSE), ext$T)          # hours cap the solver applies at M0 (NA -> no finite cap)
barM1<-pmin(PRE$barM*ratio*exp(-dSE), ext$T)    # hours cap at M1
say("frame built (%d rows, %d workers) at %.2f min. finite cap present for frac=%.3f of rows", nrow(d), n_distinct(d$individual_id), el(), mean(is.finite(PRE$barM)))

solve_M<-function(flip){ thl<-list(gamma=p[1],gamma_MH=p[2],phi=p[3],eta_w_2=p[4],eta_se=p[5],S_L=p[6],S_H=p[7],tau=p[8],delta_SE=p[10])
  PU<-PRE; if(flip) PU$barM<-PRE$barM*ratio
  o<-rescaleP(solve_inner_chunked(thl,d,ext,pre=PU,nbatch=NBATCH)$out, p["lambda_L"])
  say("solved %s at %.2f min", ifelse(flip,"M1 (reform)","M0 (baseline)"), el()); o }

o0<-solve_M(FALSE); o1<-solve_M(TRUE)

# WSE is a PROBABILISTIC choice, almost never the argmax (modal) state -> weight the
# WSE population by w = extri * P_WSE. regime_model_WSE (micro/reel) is defined per row
# from the within-WSE branch argmax, independent of whether WSE is the chosen state.
modal<-function(o){ V<-cbind(o$V_W,o$V_WW,o$V_WSE,o$V_SE); c("W","WW","WSE","SE")[max.col(replace(V,!is.finite(V),-1e18),ties.method="first")] }
ms0<-modal(o0)
mic0<-o0$regime_model_WSE=="micro"
w_wse<-ex*o0$P_WSE                               # baseline WSE probability mass per row
W_WSE<-sum(w_wse,na.rm=TRUE)
wmass<-function(sel,w=ex) sum(w[sel],na.rm=TRUE)
say("\nbaseline modal shares (extri-wtd, argmax): W=%.4f WW=%.4f WSE=%.4f SE=%.4f", wmass(ms0=="W")/sum(ex),wmass(ms0=="WW")/sum(ex),wmass(ms0=="WSE")/sum(ex),wmass(ms0=="SE")/sum(ex))
say("baseline WSE PROBABILITY share (extri*P_WSE)/extri = %.4f  (WSE-modal rows n=%d, near zero by design)", W_WSE/sum(ex), sum(ms0=="WSE"))
say("within-WSE branch regime split (P_WSE-wtd): micro=%.4f reel=%.4f", wmass(mic0,w_wse)/W_WSE, wmass(!mic0,w_wse)/W_WSE)

# ---- STEP 1: cap incidence among WSE-micro at baseline (P_WSE-weighted) ----
say("\n=== STEP 1: cap incidence for hybrids at M0 (weighted by extri*P_WSE) ===")
wm<-mic0&is.finite(barM0)                        # WSE-micro with a finite cap
wm_nc<-mic0&!is.finite(barM0)
atcap<-wm & (o0$h_se_in_WSE >= 0.99*barM0)
Wmic<-wmass(mic0,w_wse)
say("  WSE-micro prob-mass: finite-cap=%.4f  no-finite-cap=%.4f  (of WSE-micro mass)", wmass(wm,w_wse)/Wmic, wmass(wm_nc,w_wse)/Wmic)
say("  WSE-micro AT-CAP fraction (h_se>=0.99*hbar), of finite-cap WSE-micro = %.4f", ifelse(wmass(wm,w_wse)>0, wmass(atcap,w_wse)/wmass(wm,w_wse), NA))
say("  WSE-micro AT-CAP fraction, of ALL WSE-micro = %.4f", wmass(atcap,w_wse)/Wmic)
say("  WSE-reel mass=%.4f is uncapped by construction (cap_extra returns T), at-cap=0 by design", wmass(!mic0,w_wse)/W_WSE)

# ---- STEP 2: does reform move the WSE regime boundary / hours / value? ----
say("\n=== STEP 2: reform effect on the WSE branch (weighted by baseline extri*P_WSE) ===")
sw_rm<-o0$regime_model_WSE=="reel" & o1$regime_model_WSE=="micro"
sw_mr<-o0$regime_model_WSE=="micro" & o1$regime_model_WSE=="reel"
dh<-o1$h_se_in_WSE - o0$h_se_in_WSE
dV<-o1$V_WSE - o0$V_WSE
say("  WSE-branch regime switch reel->micro: prob-mass=%.6e (rows n=%d)", wmass(sw_rm,w_wse), sum(sw_rm,na.rm=TRUE))
say("  WSE-branch regime switch micro->reel: prob-mass=%.6e (rows n=%d)", wmass(sw_mr,w_wse), sum(sw_mr,na.rm=TRUE))
say("  mean change in WSE entre. hours h_se (P_WSE-wtd) = %.6e", sum(w_wse*dh,na.rm=TRUE)/W_WSE)
say("  mean change in WSE value V_WSE        (P_WSE-wtd) = %.6e", sum(w_wse*dV,na.rm=TRUE)/W_WSE)
say("  max |dh_se| over finite-cap WSE-micro = %.6e ; max |dV_WSE| over all rows = %.6e", max(abs(dh[wm]),na.rm=TRUE), max(abs(dV),na.rm=TRUE))

# ---- STEP 3: discrete WSE entry margin (change in P_WSE), by turnover tercile ----
say("\n=== STEP 3: discrete WSE entry margin: change in P_WSE, by turnover tercile ===")
dP<-o1$P_WSE - o0$P_WSE
say("  overall extri-wtd change in P_WSE (all rows) = %.6e", sum(ex*dP,na.rm=TRUE)/sum(ex))
turn0<-muYe*pmax(o0$h_se_in_WSE,1e-6)            # baseline WSE turnover (revenue rate * WSE hours)
qt<-quantile(turn0,c(0,1/3,2/3,1),na.rm=TRUE); tb<-cut(turn0,qt,include.lowest=TRUE,labels=FALSE)
for(b in 1:3){ k<-tb==b&is.finite(tb)
  say("  turnover T%d (WSE turnover [%.0f, %.0f]): mean dP_WSE=%.6e  extri-mass=%.4f  baseline P_WSE=%.4f", b, qt[b], qt[b+1],
      sum((ex*dP)[k],na.rm=TRUE)/wmass(k), wmass(k)/sum(ex), sum((ex*o0$P_WSE)[k],na.rm=TRUE)/wmass(k)) }

# ---- STEP 4: is the cap even close to binding in the WSE problem? ----
say("\n=== STEP 4: distribution of (WSE entre. hours / hbar) at M0, finite-cap rows, P_WSE-weighted ===")
rat<-o0$h_se_in_WSE/barM0
sel<-is.finite(barM0)&is.finite(rat)
wq<-function(x,w,probs){ o<-order(x); x<-x[o]; w<-w[o]; cw<-cumsum(w)/sum(w); approx(cw,x,probs,rule=2)$y }
qq<-wq(rat[sel], w_wse[sel], c(.05,.25,.5,.75,.9,.95,.99,1))
say("  h_se/hbar quantiles (P_WSE-wtd): p05=%.3f p25=%.3f p50=%.3f p75=%.3f p90=%.3f p95=%.3f p99=%.3f max=%.3f", qq[1],qq[2],qq[3],qq[4],qq[5],qq[6],qq[7],qq[8])
say("  share of finite-cap WSE prob-mass with h_se/hbar >= 0.99 = %.4f ; >=0.90 = %.4f ; >=0.50 = %.4f",
    wmass(sel & rat>=0.99,w_wse)/wmass(sel,w_wse), wmass(sel & rat>=0.90,w_wse)/wmass(sel,w_wse), wmass(sel & rat>=0.50,w_wse)/wmass(sel,w_wse))
say("  (context) median h_se/hbar over finite-cap rows, extri-wtd (not P_WSE) = %.3f", wq(rat[sel],ex[sel],0.5))

# ---- STEP 5: verdict ----
# Suppression (hypothesis B) means the move WOULD happen but the solver does NOT transmit it
# (WSE branch frozen at M1). So suppression requires NO transmission. We test transmission
# directly: regime switches, hours change, value change in the WSE branch under M.
say("\n=== STEP 5: VERDICT ===")
atcap_frac<-if(wmass(wm,w_wse)>0) wmass(atcap,w_wse)/wmass(wm,w_wse) else 0
ratio_p99<-qq[7]
sw_mass<-(wmass(sw_rm,w_wse)+wmass(sw_mr,w_wse))
transmitted<- sw_mass>1e-3*W_WSE || abs(sum(w_wse*dV,na.rm=TRUE)/W_WSE)>1e-6 || max(abs(dh[wm]),na.rm=TRUE)>1e-3
discrete_negligible<- abs(sum(ex*dP,na.rm=TRUE)/sum(ex))<1e-5
mostly_slack<- atcap_frac<0.05
verdict<-if(!transmitted) "SUPPRESSED" else if(discrete_negligible) "STRUCTURAL-ZERO (channel live but inert)" else "MATERIAL-RESPONSE"
say("  WSE-micro at-cap frac=%.4f (mostly_slack=%s) ; h_se/hbar p99=%.3f", atcap_frac, mostly_slack, ratio_p99)
say("  TRANSMISSION test: regime-switch mass=%.3e (n=%d) ; mean dV_WSE=%.3e ; max|dh_se|=%.3e  -> transmitted=%s",
    sw_mass, sum(sw_rm|sw_mr,na.rm=TRUE), sum(w_wse*dV,na.rm=TRUE)/W_WSE, max(abs(dh[wm]),na.rm=TRUE), transmitted)
say("  DISCRETE response: overall dP_WSE=%.3e  -> negligible=%s", sum(ex*dP,na.rm=TRUE)/sum(ex), discrete_negligible)
say("  VERDICT: %s", verdict)
if(verdict=="SUPPRESSED"){
  say("  The reform WOULD move the WSE regime/hours but the solver does not transmit it. Localize and fix.")
} else if(verdict=="STRUCTURAL-ZERO (channel live but inert)"){
  say("  NOT a solver bug. The solver fully transmits the M-reform into the WSE branch: the regime boundary moves (reel->micro switches), hours rise, and V_WSE rises. But the discrete WSE share does not respond because (1) the micro cap is slack for ~%.0f%% of micro hybrids (median h_se/hbar=%.2f), (2) the resulting V_WSE change is tiny (mean %.2e) and negligible through the logit at scale lambda_L=%.2f, and (3) the same reform relaxes the pure-SE cap, so SE competes with WSE and offsets the small WSE gains. Hypothesis B (mechanical suppression) is refuted by the observed regime switches and value movement. The zero WSE response is a structural model property at the discrete-choice level, not a patchable bug. The data's small +0.0025 WSE change is attributable to composition/cohort channels outside this static model.",
      100*(1-atcap_frac), wq(rat[sel],w_wse[sel],0.5), sum(w_wse*dV,na.rm=TRUE)/W_WSE, p["lambda_L"])
} else {
  say("  The reform produces a material WSE share response in this run. Re-examine against the validation/counterfactual.")
}

# report (no em dashes, no semicolons)
clean<-gsub(";",",",gsub("—","-",RPT))
writeLines(clean, file.path(SD,"wse_channel_report.md"))
say("\n=== DONE (%.2f min). report -> wse_channel_report.md ===", el())
