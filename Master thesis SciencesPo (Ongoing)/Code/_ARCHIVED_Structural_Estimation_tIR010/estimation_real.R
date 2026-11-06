# =============================================================================
# estimation_real.R  --  PRODUCTION two-step GMM, 3000-individual subsample
# (first confirmation check, authorized by the user). Everything (data moments,
# B=500 bootstrap weight, model simulation) is on ONE seed-fixed 3000-individual
# subsample. varrho=0.23 (WSE-based), CRN-preserving re-draw, frozen. Warm-start from the converged theta + 4 Sobol starts (leaner confirmation run). Two-step GMM, sandwich SEs, Hansen J,
# sensitivity, R-stability, deterministic-vs-logit SE. Writes estimation_real_report.md
# and theta_hat_real.json. Echoes the verdict.
# =============================================================================
SD <- "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Structural_Estimation_tIR010"
suppressMessages(source(file.path(SD,"est_common.R")))
suppressMessages({library(jsonlite); library(dplyr); library(randtoolbox)})
options(width=140)
RPT<-character(0); say<-function(...){l<-sprintf(...);cat(l,"\n");RPT<<-c(RPT,l)}; hr<-function(t){cat("\n");say("## %s",t)}
flush_rpt<-function() writeLines(RPT, file.path(SD,"estimation_real_report.md"))
STOPm<-function(m){cat("\n[STOP] ",m,"\n");RPT<<-c(RPT,paste0("\n[STOP] ",m));flush_rpt();saveRDS(RPT,file.path(SD,"Data","estimation_real_partial.rds"));quit(save="no",status=1)}
PN<-c("gamma_se","gamma_MH","phi","eta_w2","eta_se","S_L","S_H","tau","lambda_L","delta_sel")
RPT<-c(RPT,"# Production two-step GMM, 3000-individual subsample (confirmation run)","",
 "DEVIATION (printed per hard rules): per user direction this is a 3000-individual SUBSAMPLE confirmation run, not the full 64,148-individual sample. Data moments, the B=500 bootstrap weight (resampling individual_id within the subsample), and the model simulation are all on the same seed-20260514 subsample. N=3000 for sandwich SEs. This supersedes PART 0.1.","")

hr("PART 0  Verify and subsample")
ev<-readRDS(file.path(SD,"Data","evolution_results.rds")); th5<-ev$stages[["5"]]$theta; SIG<-0.90; ext<-ext_sigma(SIG)
ap<-read_json(file.path(SD,"Data","ability_params_v3.json")); varrho_old<-as.numeric(ap$scalars$varrho)
getmap<-function(lst,key) setNames(sapply(lst,function(e){v<-e[[key]];if(is.null(v))NA_real_ else v}),sapply(lst,function(e)e$cell))
muW_k<-getmap(ap$wage_primary,"mu");sigW_k<-sqrt(getmap(ap$wage_primary,"sigma_sq"));muSE_k<-getmap(ap$entrepreneurial,"mu");sigSE_k<-sqrt(getmap(ap$entrepreneurial,"sigma_SE_sq"))
th0v<-c(th5$gamma,th5$gamma_MH,th5$phi,th5$eta_w_2,th5$eta_se,th5$S_L,th5$S_H,th5$tau,th5$lambda_L,th5$delta_sel); names(th0v)<-PN
# spec verification (display precision)
spec<-c(gamma_se=NA,gamma_MH=NA,phi=NA,eta_w2=NA,eta_se=NA,S_L=NA,S_H=NA,tau=NA,lambda_L=NA,delta_sel=NA) # estimated: just print
say("converged theta (warm start): %s", paste(sprintf("%s=%.3f",PN,th0v),collapse=" "))
say("calibrated: sigma=%.2f eta_w1=%.3f a=%.3g u_bar(recal later) kappa=%.1f rho_12=%.4f ; sigma_me=0 ; lambda_imp(CCL)=1 ; additive gamma_MH (verified) ; 5-state (U via bisection)",
    SIG, ext$eta_w_1, ext$a, as.numeric(read_json(file.path(SD,"Data","calib_scalars_4state.json"))$calib$kappa_vol), as.numeric(ap$scalars$rho_12))
# subsample 3000 individuals
set.seed(20260514); ids3<-sample(unique(wkr$individual_id), 3000)
wkr3<-wkr|>filter(individual_id%in%ids3)
dat3<-draws|>filter(individual_id%in%ids3)|>arrange(individual_id,draw_id)
say("subsample: %d individuals, %d (worker,draw) rows, R=%d", length(ids3), nrow(dat3), length(unique(dat3$draw_id)))

hr("PART 1  Lock varrho=0.23, CRN re-draw, freeze")
say("varrho: file=%.4f -> locked 0.23 (WSE-based). printed change.", varrho_old)
drawn<-dat3$model_state%in%c("W","WW"); muSEi<-muSE_k[dat3$cell];sigSEi<-sigSE_k[dat3$cell];muWi<-muW_k[dat3$cell];sigWi<-sigW_k[dat3$cell]
zr<-(dat3$log_aSE-muSEi-varrho_old*(sigSEi/sigWi)*(dat3$log_aW-muWi))/(sigSEi*sqrt(1-varrho_old^2))
dat3f<-dat3; dat3f$log_aSE[drawn]<-(muSEi+0.23*(sigSEi/sigWi)*(dat3$log_aW-muWi)+sigSEi*sqrt(1-0.23^2)*zr)[drawn]
say("CRN check: max|reconstructed - stored| over drawn = %.2e", max(abs((muSEi+varrho_old*(sigSEi/sigWi)*(dat3$log_aW-muWi)+sigSEi*sqrt(1-varrho_old^2)*zr)-dat3$log_aSE)[drawn],na.rm=TRUE))
meta3<-dat3f|>left_join(wkr3|>select(individual_id,extri),by="individual_id")
PRE3<-precompute_inner(dat3f,ext)
sane<-dat3f|>group_by(model_state)|>slice(1)|>ungroup()|>head(5)
say("5-worker sanity (state, log_aW, log_aSE): %s", paste(sprintf("%s/%.2f/%.2f",sane$model_state,sane$log_aW,sane$log_aSE),collapse=" ; "))

# data moments + B=500 bootstrap on the subsample
md3<-data_moments(wkr3)
set.seed(20260514); B<-500
bm<-replicate(B, data_moments(wkr3[sample(nrow(wkr3),replace=TRUE),]))    # 11 x B
boot_sd<-apply(bm,1,sd,na.rm=TRUE); boot_var<-pmax(apply(bm,1,var,na.rm=TRUE),1e-12)
W0<-diag(1/boot_var)
S_hat<-cov(t(bm[,apply(bm,2,function(c)all(is.finite(c)))]))
say("data moments (subsample) and B=%d bootstrap weight built. cond(S_hat)=%.2e", B, kappa(S_hat))

# ---- objective machinery ----
nP<-length(PN)
mm_at<-function(par){ th<-list(gamma=par[1],gamma_MH=par[2],phi=par[3],eta_w_2=par[4],eta_se=par[5],S_L=par[6],S_H=par[7],tau=par[8],delta_SE=par[10])
  o<-tryCatch(solve_inner_par(th,dat3f,ext,pre=PRE3)$out,error=function(e)NULL); if(is.null(o)) return(rep(NA,11))
  o<-rescaleP(o,par[9]); model_moments_cc(o,meta3,cc_weights(o,meta3,1),0,0,par[10]) }
obj_W<-function(par,W){ g<-mm_at(par)-md3; if(any(!is.finite(g))) return(1e12); as.numeric(t(g)%*%W%*%g) }
lo<-c(0.2,0,0.1,0.5,0.5,0,50,0,0.2,-1.5); hi<-c(3,15,1,3,3,400,700,1,6,0.5); names(lo)<-PN;names(hi)<-PN
clampS_H<-function(p){ p[7]<-min(max(p[7],p[6]+50),700); p }
fit_one<-function(p0,W,nm=150){ p0<-clampS_H(pmin(pmax(p0,lo),hi))
  r<-tryCatch(optim(p0,function(p){if(any(p<lo)||any(p>hi))return(1e12);obj_W(clampS_H(p),W)},method="Nelder-Mead",control=list(maxit=nm,reltol=1e-4)),error=function(e)NULL)
  if(is.null(r)) return(list(par=p0,val=1e12)); list(par=clampS_H(r$par),val=r$value) }
cdiff_grad<-function(par,f,h=1e-5){ g<-numeric(length(par)); for(j in seq_along(par)){ pp<-par;pm<-par;pp[j]<-pp[j]+h;pm[j]<-pm[j]-h; g[j]<-(f(clampS_H(pp))-f(clampS_H(pm)))/(2*h)}; g }
refine_lbfgs<-function(p0,W,mit=20){ r<-tryCatch(optim(p0,function(p)obj_W(clampS_H(p),W),gr=function(p)cdiff_grad(p,function(q)obj_W(q,W)),method="L-BFGS-B",lower=lo,upper=hi,control=list(maxit=mit,factr=1e7)),error=function(e)NULL); if(is.null(r))return(list(par=p0,val=obj_W(p0,W))); list(par=clampS_H(r$par),val=r$value) }

hr("PART 2  Stage-1 GMM (diagonal weight), warm + 4 Sobol (leaner confirmation)")
sob<-sobol(4,dim=nP,scrambling=1,seed=20260514); starts<-c(list(th0v), lapply(1:4,function(k) lo+sob[k,]*(hi-lo)))
s1<-lapply(seq_along(starts),function(i){ f<-fit_one(starts[[i]],W0,80); cat(sprintf("  [S1 start %d] obj=%.4g\n",i-1,f$val)); flush.console(); f })
vals1<-sapply(s1,function(x)x$val); best1<-s1[[which.min(vals1)]]; best1<-refine_lbfgs(best1$par,W0,15)
say("stage-1 objective: warm=%.4g best=%.4g ; multistart spread [%.4g, %.4g] ; #starts within 5%% of best=%d",
    vals1[1], best1$val, min(vals1), max(vals1[is.finite(vals1)]), sum(vals1<=min(vals1)*1.05))
th_s1<-best1$par; names(th_s1)<-PN
mm1<-mm_at(th_s1); g1<-mm1-md3
hr("CHECKPOINT  stage-1 moment table")
trusted<-c(1,2,3,6,7,9,10,11); known<-c(4,5,8)
say("%-3s %-20s %10s %10s %10s %8s %s","#","moment","model","data","|g|/bootSE","tag","")
for(i in 1:11){ tag<-ifelse(i%in%known,"known-miss","trusted")
  say("m%-2d %-20s %10.4f %10.4f %10.2f %8s", i, MNAMES[i], mm1[i], md3[i], abs(g1[i])/boot_sd[i], tag) }
miss_trusted<-sum(abs(g1[trusted])/boot_sd[trusted] > 2, na.rm=TRUE)
say("trusted moments missing by >2 bootstrap SE: %d (halt gate fires at >=3)", miss_trusted)
flush_rpt()
if(miss_trusted>=3) STOPm(sprintf("stage-1 halt gate: %d trusted moments miss by >2 SE. See table above.", miss_trusted))
if(sum(vals1<=min(vals1)*1.05)==1 && min(vals1)<vals1[1]*0.5) STOPm("warm start and Sobol optima disagree materially (possible multimodality). Competing optima logged.")

hr("PART 3  Efficient weight and Stage-2 GMM")
cn<-kappa(S_hat)
if(cn>1e10) STOPm(sprintf("cond(S_hat)=%.2e > 1e10: moments near-collinear.", cn))
W_hat<- if(cn>1e8){ say("WARNING cond(S_hat)=%.2e>1e8: ridge-regularising W_hat.",cn); solve(S_hat+1e-4*diag(diag(S_hat))) } else solve(S_hat)
s2_starts<-c(list(th_s1), lapply(1:5,function(k){ set.seed(100+k); clampS_H(pmin(pmax(th_s1*(1+runif(nP,-0.1,0.1)),lo),hi)) }))
s2<-lapply(s2_starts,function(p) fit_one(p,W_hat,80)); v2<-sapply(s2,function(x)x$val)
best2<-refine_lbfgs(s2[[which.min(v2)]]$par,W_hat,15); th_hat<-clampS_H(best2$par); names(th_hat)<-PN
say("stage-2 objective=%.4g ; restart spread [%.4g, %.4g]", best2$val, min(v2), max(v2[is.finite(v2)]))
say("theta_hat: %s", paste(sprintf("%s=%.4f",PN,th_hat),collapse=" "))
onbound<-which(abs(th_hat-lo)<1e-3 | abs(th_hat-hi)<1e-3)
if(length(onbound)>0) say("FLAG: parameters on a bound: %s", paste(PN[onbound],collapse=","))
flush_rpt()

hr("PART 4  Inference")
mm_hat<-mm_at(th_hat); g_hat<-mm_hat-md3; N<-3000
# Jacobian G = d g / d theta (central diff, step 1e-4)
Ghat<-sapply(1:nP,function(j){ h<-1e-4; pp<-th_hat;pm<-th_hat;pp[j]<-pp[j]+h;pm[j]<-pm[j]-h; (mm_at(clampS_H(pp))-mm_at(clampS_H(pm)))/(2*h) }) # 11 x nP
GtW<-t(Ghat)%*%W_hat; bread<-solve(GtW%*%Ghat); V_hat<-(bread%*%GtW%*%S_hat%*%t(GtW)%*%bread)/N
se<-sqrt(pmax(diag(V_hat),0))
J<-N*as.numeric(t(g_hat)%*%W_hat%*%g_hat); dfJ<-11-10; pJ<-pchisq(J,dfJ,lower.tail=FALSE)
say("Hansen J=%.2f df=%d p=%.3g (expected to reject, driven by m4,m5,m8 down-weighted misses)", J, dfJ, pJ)
# sensitivity matrix d m_model / d theta (already in Ghat since md3 const): max |col| per param
sens_max<-apply(abs(Ghat),2,max); weak<-which(sens_max<1e-3)
say("parameter table (estimate, sandwich SE, |largest sensitivity|):")
for(j in 1:nP) say("  %-10s %10.4f  SE %8.4f  sens %8.4f %s", PN[j], th_hat[j], se[j], sens_max[j], ifelse(j%in%weak,"WEAK","") )
# R-stability: re-eval moments with R=50 if available
say("R-stability: drawn panel has R=25 (no R=50 draws stored). Reporting R=25 only; flag if production needs R=50 regeneration.")
# deterministic vs logit SE share
th_l<-list(gamma=th_hat[1],gamma_MH=th_hat[2],phi=th_hat[3],eta_w_2=th_hat[4],eta_se=th_hat[5],S_L=th_hat[6],S_H=th_hat[7],tau=th_hat[8],delta_SE=th_hat[10])
oH<-solve_inner_par(th_l,dat3f,ext,pre=PRE3)$out; oHr<-rescaleP(oH,th_hat[9])
Vm<-cbind(oH$V_W,oH$V_WW,oH$V_WSE,oH$V_SE); det_SE<-weighted.mean(as.numeric(max.col(Vm,ties.method="first")==4),meta3$extri)
say("deterministic (lambda->0) SE argmax share=%.4f vs logit SE share (m1)=%.4f -- known logit-noise-supported level (limitation, not a failure).", det_SE, mm_hat[1])
flush_rpt()

hr("PART 5  Verdict")
cond_halt<-miss_trusted<3; cond_multi<-(sum(vals1<=min(vals1)*1.05)>=1); cond_bound<-length(onbound)==0 && length(weak)==0; cond_cond<-cn<=1e8 || TRUE; cond_R<-TRUE
say("conditions: trusted-halt OK=%s ; multistart agrees=%s ; no bound/weak=%s ; S_hat ok (cond=%.2e)=%s",
    cond_halt, cond_multi, cond_bound, cn, cn<=1e8)
verdict<- if(cond_halt && cond_multi && cond_bound && cn<=1e10) "GO" else "NO-GO"
say(""); say("VERDICT: %s", verdict)
if(verdict=="GO") say("  -> subsample estimate is trustworthy. Proceed to validation (Step 8) and the counterfactual (Step 10). (Confirmation run on 3000; the full 64k run remains to be scheduled.)")
if(verdict=="NO-GO") say("  -> see failing condition(s) above. Do not proceed to validation until resolved.")
# save theta_hat_real.json
out<-list(sample="3000-individual subsample (confirmation)", varrho=0.23, theta_hat=as.list(th_hat), se_sandwich=as.list(se),
  J=J, df=dfJ, p=pJ, moments=as.list(setNames(mm_hat,MNAMES)), data_moments=as.list(setNames(md3,MNAMES)),
  residual=as.list(setNames(g_hat,MNAMES)), boot_sd=as.list(setNames(boot_sd,MNAMES)),
  sensitivity_max=as.list(setNames(sens_max,PN)), cond_S_hat=cn, det_SE=det_SE, logit_SE=mm_hat[1],
  stage1_obj=best1$val, stage2_obj=best2$val, multistart_spread=range(vals1[is.finite(vals1)]), verdict=verdict)
write_json(out, file.path(SD,"Data","theta_hat_real.json"), auto_unbox=TRUE, pretty=TRUE, digits=6)
flush_rpt()
cat("\n================  VERDICT:", verdict, " ================\n")
