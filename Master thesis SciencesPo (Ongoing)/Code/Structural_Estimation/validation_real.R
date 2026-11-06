# ======= Out-of-sample validation: double the ceiling M ============================
# Takes the full-sample estimate, solves the model at the old ceilings
# (82.8k BIC / 33.2k BNC) and at the new ones (170k / 70k), with everything else
# frozen, and compares the change in shares with the ITS change from
# build_its_targets.R. Only the micro hours cap bar_m = M / mu_y moves.
# Example: a BNC worker with mu_y = 40 euros/h can work 830 micro hours a year
# before the reform and 1,750 after it.
# Output: validation_real_report.md, validation_real_final.json
# ==============================================================================
# Project paths (set THESIS_CODE_ROOT or edit Code/paths.R)
if (!exists("CODE_ROOT")) source(file.path(Sys.getenv("THESIS_CODE_ROOT", "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis (Code)/Code"), "paths.R"))
SD<-STRUCT_DIR
suppressMessages(source(file.path(SD,"est_common.R"))); source(file.path(SD,"cost_dispersion.R")); source(file.path(SD,"chunked_solver.R"))
suppressMessages({library(jsonlite);library(dplyr)})
options(solver_ncores=4); NBATCH<-10; T0<-Sys.time()
RPT<-c(); say<-function(...){l<-sprintf(...);cat(l,"\n");flush.console();RPT<<-c(RPT,l)}; el<-function()as.numeric(Sys.time()-T0,units="hours")
STOPm<-function(m){say("\n[STOP] %s",m);writeLines(RPT,file.path(SD,"validation_real_report.md"));quit(save="no",status=1)}
PN<-c("gamma_se","gamma_MH","phi","eta_w2","eta_se","S_L","S_H","tau","lambda_L","delta_sel")

# ======= Part 0: load the estimate =================================================
j<-read_json(file.path(SD,"Data/theta_hat_full.json")); p<-sapply(PN,function(n)as.numeric(j$theta_hat[[n]]))
exp_v<-c(gamma_se=1.49,gamma_MH=11.6,phi=0.758,eta_w2=1.85,eta_se=1.90,S_L=195,S_H=360,tau=0.069,lambda_L=2.30,delta_sel=-0.41)
say("=== PART 0: production estimate (theta_hat_full.json) ===")
for(n in PN) say("  %-10s %8.4f (spec ~%.3f) %s",n,p[n],exp_v[n],ifelse(abs(p[n]-exp_v[n])<0.05*max(1,abs(exp_v[n]))+0.01,"match","CHECK"))
wk<-unlist(j$weak_id); say("S WEAK-ID flagged: %s", paste(wk,collapse=","))
if(!all(c("S_L","S_H")%in%wk)) STOPm("S_L/S_H not flagged WEAK-ID in loaded object")
say("config: midpoint ability basis, varrho=0.23, sigma_cost=0.07 (calibrated), additive gamma_MH, 5 states (W,WW,WSE,SE,U; u_bar bisection), sigma_me=0, lambda_imp=1")
say("REMINDER: S_L,S_H structurally unidentified -> every magnitude here is S-dependent and PROVISIONAL pending the Part 5 S sweep.")

# ======= Part 1: ITS targets (fitted 2019Q4 minus pre-reform mean) ==================
its<-read.csv(file.path(SD,"Data/its_fitted_2019q4.csv"),stringsAsFactors=FALSE)
its$Delta<-its$fitted_share_2019q4-its$pre_reform_mean_share
g<-function(s,col)its[[col]][its$state==s]
sum5<-sum(sapply(c("W","WW","WSE","SE","U"),function(s)g(s,"fitted_share_2019q4")))
say("\n=== PART 1: ITS targets ===  five-state fitted-2019Q4 sum=%.4f",sum5)
if(sum5<0.97||sum5>1.0) STOPm(sprintf("ITS five-state sum %.4f outside [0.97,1.0]",sum5))
say("observed_Delta_s (fitted2019Q4 - pre_mean):")
for(s in c("SE","WW","WSE","W","U","SE_micro","SE_reel","WSE_micro")) say("  %-9s Delta=%+.4f (SE %.4f)",s,g(s,"Delta"),g(s,"se_fitted_2019q4"))
obsSE<-g("SE","Delta"); obsDual<-g("WW","Delta")+g("WSE","Delta"); obsWSE<-g("WSE","Delta")

# ======= Frozen frame: varrho = 0.23 re-draw and cost dispersion 0.07 ================
ext<-ext_sigma(0.90);s2y<-ext$sigma_y_sq;Tcap<-as.numeric(ext$T);ap<-read_json(file.path(SD,"Data/ability_params_v3.json"));vo<-as.numeric(ap$scalars$varrho)
ca<-read_json(file.path(SD,"Data/calib_scalars_4state.json"));kap<-as.numeric(ca$calib$kappa_reel);tIR<-as.numeric(ca$calib$t_IR)
gm<-function(l,k)setNames(sapply(l,function(e){v<-e[[k]];if(is.null(v))NA else v}),sapply(l,function(e)e$cell))
muW<-gm(ap$wage_primary,"mu");sigW<-sqrt(gm(ap$wage_primary,"sigma_sq"));muSE<-gm(ap$entrepreneurial,"mu");sigSE<-sqrt(gm(ap$entrepreneurial,"sigma_SE_sq"))
datF<-draws|>arrange(individual_id,draw_id);dr<-datF$model_state%in%c("W","WW");mSi<-muSE[datF$cell];sSi<-sigSE[datF$cell];mWi<-muW[datF$cell];sWi<-sigW[datF$cell]
zr<-(datF$log_aSE-mSi-vo*(sSi/sWi)*(datF$log_aW-mWi))/(sSi*sqrt(1-vo^2));datFf<-datF;datFf$log_aSE[dr]<-(mSi+0.23*(sSi/sWi)*(datF$log_aW-mWi)+sSi*sqrt(1-0.23^2)*zr)[dr]
datFf<-apply_cost_dispersion(datFf,kap,tIR,sigma_cost=0.07)
ex<-(datFf|>left_join(wkr|>select(individual_id,extri),by="individual_id"))$extri
muY<-exp(datFf$log_aSE+0.5*s2y); rm(datF,zr,mSi,sSi,mWi,sWi,dr);invisible(gc())
PRE<-precompute_inner(datFf,ext)
# Ceiling ratio M1 / M0 by sector: BIC x 2.05, BNC x 2.11
acl<-datFf$abatement_class; ratio<-ifelse(acl%in%c(1,2),170000/82800,ifelse(acl==3,70000/33200,170000/82800))
dSE<-p["delta_sel"]; capM0<-pmin(ifelse(is.na(PRE$barM),Tcap,PRE$barM)*exp(-dSE),Tcap)
say("\nframe ready at %.2fh. M-flip ratio: BIC=%.3f BNC=%.3f",el(),170000/82800,70000/33200)

# Solve at given fixed costs, before (flip = FALSE) or after (flip = TRUE) the reform
solve_at<-function(SL,SH,flip){ thl<-list(gamma=p[1],gamma_MH=p[2],phi=p[3],eta_w_2=p[4],eta_se=p[5],S_L=SL,S_H=SH,tau=p[8],delta_SE=p[10])
  PU<-PRE; if(flip) PU$barM<-PRE$barM*ratio
  rescaleP(solve_inner_chunked(thl,datFf,ext,pre=PU,nbatch=NBATCH)$out, p[9]) }
# Weighted shares of the four states
shares<-function(o){c(W=sum(ex*o$P_W,na.rm=T)/sum(ex),WW=sum(ex*o$P_WW,na.rm=T)/sum(ex),WSE=sum(ex*o$P_WSE,na.rm=T)/sum(ex),SE=sum(ex*o$P_SE,na.rm=T)/sum(ex))}

# ======= Part 2: shares before and after the reform ================================
say("\n=== PART 2: baseline (M0) and reform (M1) at S=(195,360), %.2fh ===",el())
o0<-solve_at(p["S_L"],p["S_H"],FALSE); s0<-shares(o0); say("solved M0 at %.2fh",el())
o1<-solve_at(p["S_L"],p["S_H"],TRUE);  s1<-shares(o1); say("solved M1 at %.2fh",el())
dual0<-s0["WW"]+s0["WSE"]; dual1<-s1["WW"]+s1["WSE"]; hyb0<-s0["WSE"]/dual0
say("baseline shares: SE=%.4f dual=%.4f hybrid-of-dual=%.4f W=%.4f (in-sample anchors ~0.106/0.020/0.294)",s0["SE"],dual0,hyb0,s0["W"])
mDsSE<-s1["SE"]-s0["SE"]; mDsDual<-dual1-dual0; mDsWSE<-s1["WSE"]-s0["WSE"]; mDsW<-s1["W"]-s0["W"]
say("Model_Delta_s: SE=%+.4f dual=%+.4f WSE=%+.4f W=%+.4f (U held fixed: model U is the calibrated outside option, 4-state choice)",mDsSE,mDsDual,mDsWSE,mDsW)

# ======= Part 3: how many micro workers sit at the old cap ==========================
# Note: the "turnover" tertiles below are tertiles of hourly ability mu_y
mic<-o0$regime_model_SE=="micro"; atcap<-mic & (o0$h_se_in_SE >= 0.99*capM0)
tt<-cut(muY,quantile(muY,c(0,1/3,2/3,1),na.rm=T),include.lowest=T,labels=c("low","mid","high"))
mass_mic<-sum((ex*o0$P_SE)[mic],na.rm=T); atcap_frac<-sum((ex*o0$P_SE)[atcap],na.rm=T)/max(mass_mic,1e-9)
say("\n=== PART 3: eligibility-cap incidence (baseline M0) ===")
say("at-cap fraction among micro SE workers = %.3f",atcap_frac)
for(L in c("low","mid","high")){k<-mic&tt==L; kc<-atcap&tt==L; say("  turnover %-4s: at-cap frac=%.3f (of micro mass %.3f)",L,sum((ex*o0$P_SE)[kc],na.rm=T)/max(sum((ex*o0$P_SE)[k],na.rm=T),1e-9),sum((ex*o0$P_SE)[k],na.rm=T)/mass_mic)}
hi_atcap<-sum((ex*o0$P_SE)[atcap&tt=="high"],na.rm=T)/max(sum((ex*o0$P_SE)[mic&tt=="high"],na.rm=T),1e-9)
capv<-if(atcap_frac>0.15 && hi_atcap>0.05) "CAP-BINDS" else "CAP-SLACK"
say("CAP mini-verdict: %s (%s)",capv, if(capv=="CAP-BINDS")"the M-reform has a real eligibility margin to act on" else "cap barely binds at baseline; reform acts via regime-boundary crossings, response small, read with the flat-gradient miss")

# ======= Part 4: who enters (rows whose SE + WSE probability goes up) ================
dP<-(o1$P_SE+o1$P_WSE)-(o0$P_SE+o0$P_WSE); induced<-pmax(dP,0)*ex; tot_ind<-sum(induced,na.rm=T)
say("\n=== PART 4: turnover/scale composition of induced SE+WSE entry ===  total induced mass=%.4f",tot_ind)
for(L in c("low","mid","high")) say("  turnover %-4s: %.1f%% of induced entry",L,100*sum(induced[tt==L],na.rm=T)/max(tot_ind,1e-9))
for(cl in c(1,2,3)) say("  sector class %d: %.1f%% of induced entry",cl,100*sum(induced[acl==cl],na.rm=T)/max(tot_ind,1e-9))
mic1<-o1$regime_model_SE=="micro"; say("  induced entry in micro regime at M1: %.1f%%",100*sum(induced[mic1],na.rm=T)/max(tot_ind,1e-9))
hi_ind<-sum(induced[tt=="high"],na.rm=T)/max(tot_ind,1e-9)
compv<-if(hi_ind>0.40) "CONCENTRATED" else "DISPLACED"
say("COMPOSITION mini-verdict: %s (high-turnover share of induced=%.1f%%) %s",compv,100*hi_ind, if(compv=="CONCENTRATED")"response sits where the ceiling bound" else "flat gradient displaced the response off the biting margin; lean on the cross-reform ratio")

# ======= Part 5: repeat for a range of fixed costs (S_L, S_H) =======================
say("\n=== PART 5: S-robustness (re-run M0/M1 across the S band) ===")
Sband<-list(c(100,250),c(195,360),c(300,450),c(400,550)); sb_rows<-list()
for(S in Sband){ if(identical(S,c(195,360))){oo0<-o0;oo1<-o1}else{oo0<-solve_at(S[1],S[2],FALSE);oo1<-solve_at(S[1],S[2],TRUE);say("  S=(%d,%d) solved at %.2fh",S[1],S[2],el())}
  ss0<-shares(oo0);ss1<-shares(oo1); micb<-oo0$regime_model_SE=="micro"; acb<-micb&(oo0$h_se_in_SE>=0.99*capM0)
  dPb<-(oo1$P_SE+oo1$P_WSE)-(oo0$P_SE+oo0$P_WSE); indb<-pmax(dPb,0)*ex
  sb_rows[[paste(S,collapse="_")]]<-data.frame(S_L=S[1],S_H=S[2],dSE_SE=ss1["SE"]-ss0["SE"],dSE_dual=(ss1["WW"]+ss1["WSE"])-(ss0["WW"]+ss0["WSE"]),
    atcap=sum((ex*oo0$P_SE)[acb],na.rm=T)/max(sum((ex*oo0$P_SE)[micb],na.rm=T),1e-9), hi_ind=sum(indb[tt=="high"],na.rm=T)/max(sum(indb,na.rm=T),1e-9)) }
sb<-do.call(rbind,sb_rows)
say("S band results:"); for(i in 1:nrow(sb)) say("  S=(%3.0f,%3.0f): Model_dSE_SE=%+.4f dSE_dual=%+.4f at-cap=%.3f hi-turn-induced=%.1f%%",sb$S_L[i],sb$S_H[i],sb$dSE_SE[i],sb$dSE_dual[i],sb$atcap[i],100*sb$hi_ind[i])
rngSE<-range(sb$dSE_SE); sign_stable<-all(sign(sb$dSE_SE)==sign(mDsSE)) && sign(mDsSE)!=0
say("Model_Delta_s[SE] range over S band: [%+.4f, %+.4f] ; sign stable=%s",rngSE[1],rngSE[2],sign_stable)

# ======= Part 6: compare with the ITS and give a verdict ============================
say("\n=== PART 6: compare, rank, verdict ===")
ratioSE<-mDsSE/obsSE; ratioDual<-mDsDual/obsDual
say("SE  : model_Delta=%+.4f observed_Delta=%+.4f sign-agree=%s ratio=%.2f",mDsSE,obsSE,sign(mDsSE)==sign(obsSE),ratioSE)
say("dual: model_Delta=%+.4f observed_Delta=%+.4f sign-agree=%s ratio=%.2f",mDsDual,obsDual,sign(mDsDual)==sign(obsDual),ratioDual)
say("ranking: model SE Delta=%+.4f vs WSE Delta=%+.4f -> model says %s ; aggregate ITS has SE(%.4f)>WSE(%.4f) -> %s",
    mDsSE,mDsWSE,ifelse(mDsSE>mDsWSE,"SE>WSE","WSE>SE"),obsSE,obsWSE,ifelse(obsSE>obsWSE,"SE>WSE","WSE>SE"))
say("m11 carry-through: mean log SE earnings model 2.070 vs data 1.931 (over-predicts by 0.14 log pts)")
signSE_ok<-sign(mDsSE)==sign(obsSE); magSE_ok<-(abs(ratioSE)>=0.5 && abs(ratioSE)<=2.0); dual_ok<-sign(mDsDual)==sign(obsDual)
rankrev<-(mDsSE>mDsWSE)!=(obsSE>obsWSE); base_ok<-(sum5>=0.97&&sum5<=1.0)
verdict<-if(!signSE_ok || !sign_stable || !base_ok) "NO-GO" else if(magSE_ok && dual_ok && !rankrev) "GO" else "CONDITIONAL GO"
say("\nVERDICT: %s",verdict)
if(verdict=="NO-GO") say("  failure: %s",paste(c(if(!signSE_ok)"SE sign disagrees",if(!sign_stable)"SE sign flips in S band",if(!base_ok)"ITS sum check failed"),collapse="; "))
if(verdict=="CONDITIONAL GO") say("  reconcile in text: %s",paste(c(if(!magSE_ok)sprintf("magnitude ratio %.2f outside [0.5,2.0] (attenuation / base difference: model 4-state employed base vs ITS all-actives)",ratioSE),if(rankrev)"SE-vs-WSE ranking reversed vs aggregate ITS",if(compv=="DISPLACED")"composition DISPLACED off the biting margin"),collapse="; "))
if(verdict=="GO") say("  proceed to Step 10: headline = cross-reform ratio, second = composition, magnitude under the S band.")
# Save
out<-list(theta_source="theta_hat_full.json",observed=list(SE=obsSE,dual=obsDual,WSE=obsWSE),baseline_shares=as.list(s0),
  model_Delta_s=list(SE=mDsSE,dual=mDsDual,WSE=mDsWSE,W=mDsW),cap=list(atcap_frac=atcap_frac,hi_atcap=hi_atcap,verdict=capv),
  composition=list(hi_turn_share=hi_ind,verdict=compv),S_band=sb,SE_range=rngSE,sign_stable=sign_stable,
  ratios=list(SE=ratioSE,dual=ratioDual),verdict=verdict,elapsed_h=el())
write_json(out,file.path(SD,"validation_real_final.json"),auto_unbox=T,pretty=T,digits=6)
writeLines(RPT,file.path(SD,"validation_real_report.md"))
cat(sprintf("\n=== VALIDATION COMPLETE: %s (%.2fh) ===\n",verdict,el()))
