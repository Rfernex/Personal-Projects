# =============================================================================
# diag_se_margin.R
# Decompose the ~0.5% deterministic SE share into a setup-cost (S) piece and a
# genuine return-gap piece, then zero S as a counterfactual (no re-estimation,
# CRN preserved). Theta held at converged values (varrho=0.23, reconciled basis,
# delta_sel = -0.584 from the 1-D re-estimate). Writes diag_se_margin.md.
# =============================================================================
SD <- "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Structural_Estimation_tIR010"
suppressMessages(source(file.path(SD,"est_common.R")))
suppressMessages({library(jsonlite); library(dplyr)})
options(width=130)
RPT<-character(0); say<-function(...){l<-sprintf(...);cat(l,"\n");RPT<<-c(RPT,l)}; hr<-function(t){cat("\n");say("## %s",t)}
STOPm<-function(m){cat("\n[STOP] ",m,"\n");RPT<<-c(RPT,paste0("\n[STOP] ",m));writeLines(RPT,file.path(SD,"diag_se_margin.md"));quit(save="no",status=1)}
wmean<-function(x,w){ok<-is.finite(x)&is.finite(w)&w>0;sum(x[ok]*w[ok])/sum(w[ok])}
wq<-function(x,w,p){ok<-is.finite(x)&is.finite(w)&w>0;x<-x[ok];w<-w[ok];o<-order(x);cw<-cumsum(w[o])/sum(w);x[o][which(cw>=p)[1]]}
wvar<-function(x,w){ok<-is.finite(x)&is.finite(w)&w>0;m<-wmean(x[ok],w[ok]);sum(w[ok]*(x[ok]-m)^2)/sum(w[ok])}
wcov<-function(x,y,w){ok<-is.finite(x)&is.finite(y)&is.finite(w)&w>0;mx<-wmean(x[ok],w[ok]);my<-wmean(y[ok],w[ok]);sum(w[ok]*(x[ok]-mx)*(y[ok]-my))/sum(w[ok])}
wslope<-function(y,z,w,g){ok<-is.finite(y)&is.finite(z)&is.finite(w)&w>0;y<-y[ok];z<-z[ok];w<-w[ok];g<-g[ok];dm<-function(v)v-ave(v*w,g,FUN=sum)/ave(w,g,FUN=sum);wcov(dm(z),dm(y),w)/wvar(dm(z),w)}
RPT<-c(RPT,"# SE-margin decomposition: setup cost S versus flat returns","",
  "Theta held at converged values. varrho=0.23 (re-drawn CRN-preserving), delta_sel=-0.584 (reconciled 1-D), all else at stage 5. S zeroed only in the counterfactual. No re-draw in the S step.","")

hr("Setup (converged reconciled config)")
ev<-readRDS(file.path(SD,"Data","evolution_results.rds")); if(is.null(ev$stages[["5"]])) STOPm("evolution_results.rds stage 5 missing.")
th5<-ev$stages[["5"]]$theta; SIG<-0.90; ext<-ext_sigma(SIG)
for(fn in c("rescaleP","model_moments_cc","precompute_inner","solve_inner_par","cc_weights")) if(!exists(fn)) STOPm(paste0("missing function: ",fn))
ap<-read_json(file.path(SD,"Data","ability_params_v3.json")); varrho0<-as.numeric(ap$scalars$varrho)
getmap<-function(lst,key) setNames(sapply(lst,function(e){v<-e[[key]];if(is.null(v))NA_real_ else v}),sapply(lst,function(e)e$cell))
muW_k<-getmap(ap$wage_primary,"mu");sigW_k<-sqrt(getmap(ap$wage_primary,"sigma_sq"));muSE_k<-getmap(ap$entrepreneurial,"mu");sigSE_k<-sqrt(getmap(ap$entrepreneurial,"sigma_SE_sq"))
delta_sel<- -0.5841; lambda_L<-th5$lambda_L; extri<-meta$extri
cellv<-dat$cell; sectorv<-ifelse(is.na(dat$abatement_class),"none",as.character(dat$abatement_class)); fe_sc<-paste(cellv,sectorv,sep="|")
say("config: varrho 0.23 (baseline %.4f), delta_sel=%.4f, lambda_L=%.4f, S_L=%.0f S_H=%.0f (hours-equivalent)", varrho0, delta_sel, lambda_L, th5$S_L, th5$S_H)
say("DEVIATION (printed): D is computed at the (worker,draw) row level, not collapsed per worker, so the share(D>0) reproduces the deterministic SE argmax share exactly. ability_params_v3.json used.")

# varrho=0.23 CRN re-draw
drawn<-dat$model_state%in%c("W","WW"); muSEi<-muSE_k[dat$cell];sigSEi<-sigSE_k[dat$cell];muWi<-muW_k[dat$cell];sigWi<-sigW_k[dat$cell]
zr<-(dat$log_aSE-muSEi-varrho0*(sigSEi/sigWi)*(dat$log_aW-muWi))/(sigSEi*sqrt(1-varrho0^2)); v1<-0.23
laSE_new<-dat$log_aSE; laSE_new[drawn]<-(muSEi+v1*(sigSEi/sigWi)*(dat$log_aW-muWi)+sigSEi*sqrt(1-v1^2)*zr)[drawn]
say("CRN check: max|reconstructed - stored| over drawn = %.2e", max(abs((muSEi+varrho0*(sigSEi/sigWi)*(dat$log_aW-muWi)+sigSEi*sqrt(1-varrho0^2)*zr)-dat$log_aSE)[drawn],na.rm=TRUE))
dat2<-dat; dat2$log_aSE<-laSE_new; PRE2<-precompute_inner(dat2,ext)
thS <-list(gamma=th5$gamma,gamma_MH=th5$gamma_MH,phi=th5$phi,eta_w_2=th5$eta_w_2,eta_se=th5$eta_se,S_L=th5$S_L,S_H=th5$S_H,tau=th5$tau,delta_SE=delta_sel)
oS <-rescaleP(solve_inner_par(thS,dat2,ext,pre=PRE2)$out, lambda_L)

hr("STEP 1  Decompose the deterministic SE gap")
maxoth<-pmax(oS$V_W,oS$V_WW,oS$V_WSE); D<-oS$V_SE - maxoth
detSE_before<-wmean(as.numeric(D>0),extri)
say("D = V_SE - max(V_W,V_WW,V_WSE), extri-weighted over (worker,draw):")
say("  median=%.3f  IQR=[%.3f, %.3f]  share(D>0)=%.4f  (confirms deterministic SE share ~0.005: %s)",
    wq(D,extri,.5), wq(D,extri,.25), wq(D,extri,.75), detSE_before, ifelse(abs(detSE_before-0.005)<0.004,"yes","CHECK"))
# S=0 re-solve (needed for the setup-cost piece and STEP 2)
th0<-thS; th0$S_L<-0; th0$S_H<-0; o0<-rescaleP(solve_inner_par(th0,dat2,ext,pre=PRE2)$out, lambda_L)
dVS<-o0$V_SE - oS$V_SE                      # utility gain in V_SE from removing S (setup-cost piece)
D0 <-o0$V_SE - pmax(o0$V_W,o0$V_WW,o0$V_WSE)  # gap after removing S
nm<-D>=-2 & D<=0                            # near-margin rows
say("near-margin rows (D in [-2,0]): %d of %d, extri-weight %.3f", sum(nm), length(D), sum(extri[nm])/sum(extri))
say("  median setup-cost piece  (V_SE gain from S->0)  = %.3f utils", wq(dVS[nm],extri[nm],.5))
say("  median residual gap after S->0 (D at S=0)        = %.3f utils", wq(D0[nm],extri[nm],.5))
say("  reading: of the median near-margin gap %.3f, S accounts for %.3f and flat returns leave %.3f still below the margin.",
    wq(D[nm],extri[nm],.5), wq(dVS[nm],extri[nm],.5), wq(D0[nm],extri[nm],.5))

hr("STEP 2  Counterfactual S_L=S_H=0 (no re-estimation, CRN preserved)")
detSE_after<-wmean(as.numeric(D0>0),extri)
mmS<-model_moments_cc(oS,meta,cc_weights(oS,meta,1),0,0,delta_sel); SE_logit_before<-mmS[1]
mm0<-model_moments_cc(o0,meta,cc_weights(o0,meta,1),0,0,delta_sel); SE_logit_after <-mm0[1]
grad_after<-wslope(o0$P_SE, dat2$log_aSE-dat2$log_aW, extri, fe_sc)
say("deterministic (lambda->0) SE argmax share : before=%.4f  after=%.4f", detSE_before, detSE_after)
say("logit SE share at lambda_L=2.13            : before=%.4f  after=%.4f  (brief reference before approx 0.082)", SE_logit_before, SE_logit_after)
say("within sector-by-cell sorting gradient after = %.5f (must stay positive)", grad_after)

hr("STEP 3  Verdict")
setup_driven<- detSE_after>0.03; returns_flat<- detSE_after<0.015
verdict<- if(grad_after<=0) "RED (gradient flipped, escalate)" else if(setup_driven) "SETUP-DRIVEN" else if(returns_flat) "RETURNS-FLAT" else "INTERMEDIATE"
say("deterministic SE after S->0 = %.4f  (SETUP-DRIVEN if >0.03 ; RETURNS-FLAT if <0.015)", detSE_after)
say("")
say("VERDICT: %s", verdict)
if(verdict=="SETUP-DRIVEN") say("  -> the flat deterministic share is largely a setup-cost artifact. Re-examine how S enters and its magnitude before the real run, since a lower S gives a structurally-supported SE margin with no model change.")
if(verdict=="RETURNS-FLAT") say("  -> entrepreneurial returns are genuinely flat in this data. The observed SE rate cannot be reproduced by deterministic returns. Frame the thesis as modeling the margin of response rather than the level of self-employment, and proceed to the real run on that framing.")
if(verdict=="INTERMEDIATE") say("  -> between thresholds: S matters but does not fully restore the margin. Report both pieces; lean toward the returns-flat framing for the level while noting S as a secondary lever.")
say("")
say("Six numbers: D median=%.3f share(D>0)=%.4f | det SE before=%.4f after=%.4f | logit SE before=%.4f after=%.4f | gradient after=%.5f",
    wq(D,extri,.5), detSE_before, detSE_before, detSE_after, SE_logit_before, SE_logit_after, grad_after)
writeLines(RPT, file.path(SD,"diag_se_margin.md"))
cat("\n================  VERDICT:", verdict, " ================\n")
