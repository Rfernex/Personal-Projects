# ======= Full-sample two-step GMM (the thesis estimate) ============================
# Estimates the 10 parameters on all 64,148 workers x 25 draws by matching 13
# pre-reform moments (the 11 of est_common.R + the micro share below and above
# the median SE turnover). sigma = 0.9 and sigma_cost = 0.07 are fixed.
# Stage 1 minimises with a diagonal weight, stage 2 with the inverse bootstrap
# covariance of the moments. Starts from stage 5 of the lever scripts.
# The run stalled in its third stage-2 start, so the reported theta and SEs come
# from recover_full_se.R, applied to the checkpoint saved by this script.
# Output: Data/theta_hat_full.json
# ==============================================================================
# Project paths (set THESIS_CODE_ROOT or edit Code/paths.R)
if (!exists("CODE_ROOT")) source(file.path(Sys.getenv("THESIS_CODE_ROOT", "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis (Code)/Code"), "paths.R"))
SD<-STRUCT_DIR
suppressMessages(source(file.path(SD,"est_common.R"))); source(file.path(SD,"cost_dispersion.R")); source(file.path(SD,"chunked_solver.R"))
suppressMessages({library(jsonlite);library(dplyr)})
options(solver_ncores=4)   # 4 parallel workers fit in 16GB of memory
NBATCH<-10   # solve in 10 batches to bound memory
# Timer and a logger that also writes to the report
T0<-Sys.time(); RPT<-c(); say<-function(...){l<-sprintf(...);cat(l,"\n");flush.console();RPT<<-c(RPT,l)}
el<-function()as.numeric(Sys.time()-T0,units="hours")
# Parameter and moment names
PN<-c("gamma_se","gamma_MH","phi","eta_w2","eta_se","S_L","S_H","tau","lambda_L","delta_sel")
MN<-c(MNAMES,"micro_lo_turn","micro_hi_turn")
# Calibration, stage 5 starting values, sigma = 0.9, cell ability parameters
ca<-read_json(file.path(SD,"Data/calib_scalars_4state.json"));kap<-as.numeric(ca$calib$kappa_reel);tIR<-as.numeric(ca$calib$t_IR)
ev<-readRDS(file.path(SD,"Data/evolution_results.rds"));th5<-ev$stages[["5"]]$theta;ext<-ext_sigma(0.90);s2y<-ext$sigma_y_sq
ap<-read_json(file.path(SD,"Data/ability_params_v3.json"));vo<-as.numeric(ap$scalars$varrho)
gm<-function(l,k)setNames(sapply(l,function(e){v<-e[[k]];if(is.null(v))NA else v}),sapply(l,function(e)e$cell))
muW<-gm(ap$wage_primary,"mu");sigW<-sqrt(gm(ap$wage_primary,"sigma_sq"));muSE<-gm(ap$entrepreneurial,"mu");sigSE<-sqrt(gm(ap$entrepreneurial,"sigma_SE_sq"))
SIGMA_COST<-0.07
say("=== FULL-SAMPLE GMM === start %s ; sigma_cost=%.2f (calibrated) ; sigma=0.90",format(T0),SIGMA_COST)

# ======= Full sample ========================================================
wkrF<-wkr; datF<-draws|>arrange(individual_id,draw_id)
say("full sample: %d individuals, %d draw-rows",length(unique(datF$individual_id)),nrow(datF))
# Re-draw entrepreneurial ability of W and WW workers with varrho = 0.23 instead of
# the estimated value, reusing the same random numbers (zr recovers them)
dr<-datF$model_state%in%c("W","WW");mSi<-muSE[datF$cell];sSi<-sigSE[datF$cell];mWi<-muW[datF$cell];sWi<-sigW[datF$cell]
zr<-(datF$log_aSE-mSi-vo*(sSi/sWi)*(datF$log_aW-mWi))/(sSi*sqrt(1-vo^2))
datFf<-datF;datFf$log_aSE[dr]<-(mSi+0.23*(sSi/sWi)*(datF$log_aW-mWi)+sSi*sqrt(1-0.23^2)*zr)[dr]
# Give every row its own operating-cost ratio (sigma_cost fixed)
datFf<-apply_cost_dispersion(datFf,kap,tIR,sigma_cost=SIGMA_COST)
fw<-attr(datFf,"cost_disp")$frac_micro_win
meta<-datFf|>left_join(wkrF|>select(individual_id,extri),by="individual_id");ex<-meta$extri;muY<-exp(datFf$log_aSE+0.5*s2y)
say("building precompute on full sample ..."); PRE<-precompute_inner(datFf,ext)
rm(datF,zr,mSi,sSi,mWi,sWi,dr); invisible(gc())   # free the copy made before the re-draw
say("frac SE rows micro-rate>reel-rate = %.3f ; precompute done at %.2fh ; mem freed",fw,el())

# ======= Data moments and bootstrap ================================================
# Two extra moments: micro share among SE below / above the median turnover
# (turnover = hourly revenue x hours). 500 bootstrap resamples of workers give
# the moment standard deviations (boot_sd) and covariance S_hat.
seD<-wkrF|>filter(model_state=="SE",is.finite(log_aSE_obs),is.finite(h_pri),h_pri>0)|>mutate(turn=exp(log_aSE_obs)*h_pri,micro=as.numeric(regime_sub=="micro"));TURN_THR<-median(seD$turn,na.rm=T)
dmom<-function(d){b<-data_moments(d);se<-d|>filter(model_state=="SE",is.finite(log_aSE_obs),is.finite(h_pri),h_pri>0)|>mutate(turn=exp(log_aSE_obs)*h_pri,micro=as.numeric(regime_sub=="micro"))
  lo<-with(se,sum(extri*micro*(turn<TURN_THR))/max(sum(extri*(turn<TURN_THR)),1e-9));hi<-with(se,sum(extri*micro*(turn>=TURN_THR))/max(sum(extri*(turn>=TURN_THR)),1e-9));c(b,micro_lo=lo,micro_hi=hi)}
md<-dmom(wkrF)
set.seed(20260514);B<-500;bm<-replicate(B,dmom(wkrF[sample(nrow(wkrF),replace=T),]))
boot_sd<-apply(bm,1,sd,na.rm=T);W0<-diag(1/pmax(apply(bm,1,var,na.rm=T),1e-12));S_hat<-cov(t(bm[,apply(bm,2,function(c)all(is.finite(c)))]))
say("data moments + %d bootstrap reps done at %.2fh ; TURN_THR=%.0f",B,el(),TURN_THR)

# ======= Model moments at a parameter vector =========================================
# Solve the model, apply the logit scale, then compute the 11 moments plus the two
# turnover moments. Note: model turnover uses exp(log_aSE + s2y/2) without delta_sel,
# while the data side uses exp(log_aSE_obs), so the two are not on the same scale.
NM<-13
mm_at<-function(par){th<-list(gamma=par[1],gamma_MH=par[2],phi=par[3],eta_w_2=par[4],eta_se=par[5],S_L=par[6],S_H=par[7],tau=par[8],delta_SE=par[10])
  o<-tryCatch(solve_inner_chunked(th,datFf,ext,pre=PRE,nbatch=NBATCH)$out,error=function(e)NULL);if(is.null(o))return(rep(NA,NM));o<-rescaleP(o,par[9])
  base<-model_moments_cc(o,meta,cc_weights(o,meta,1),0,0,par[10]);ann<-muY*pmax(o$h_se_in_SE,1);mic<-as.numeric(o$regime_model_SE=="micro");m<-ex*o$P_SE
  lo<-sum((m*mic)[ann<TURN_THR],na.rm=T)/max(sum(m[ann<TURN_THR],na.rm=T),1e-9);hi<-sum((m*mic)[ann>=TURN_THR],na.rm=T)/max(sum(m[ann>=TURN_THR],na.rm=T),1e-9);c(base,lo,hi)}
# Search bounds, and S_H kept at least 50 hours above S_L
lo<-c(0.2,0,0.1,0.5,0.5,0,50,0,0.2,-1.5);hi<-c(3,15,1,3,3,400,700,1,6,0.5);cl<-function(p){p[7]<-min(max(p[7],p[6]+50),700);p}
# GMM objective g'Wg, with a checkpoint every 10 evaluations
EVAL<-0
objW<-function(p,W){EVAL<<-EVAL+1;if(any(p<lo)||any(p>hi))return(1e12);g<-mm_at(cl(p))-md;v<-if(any(!is.finite(g)))1e12 else as.numeric(t(g)%*%W%*%g)
  if(EVAL%%10==0){say("[eval %4d] obj=%.3g  elapsed=%.2fh",EVAL,v,el());ckpt(sprintf("eval%d",EVAL),cl(p))};v}
ckpt<-function(tag,th)write_json(list(tag=tag,elapsed_h=el(),theta=as.list(setNames(th,PN))),file.path(SD,"Data/checkpoint_full.json"),auto_unbox=T,pretty=T,digits=6)
# Starting values = lever stage 5
th0<-c(th5$gamma,th5$gamma_MH,th5$phi,th5$eta_w_2,th5$eta_se,th5$S_L,th5$S_H,th5$tau,th5$lambda_L,th5$delta_sel)

# ======= Stage 1: diagonal weight (1 / bootstrap variance) =========================
say("STAGE 1 (diagonal W0), warm start, maxit 100 ...")
r1<-optim(th0,objW,W=W0,method="Nelder-Mead",control=list(maxit=100,reltol=1e-5));th_s1<-cl(r1$par);ckpt("stage1",th_s1)
mm1<-mm_at(th_s1);g1<-mm1-md;trusted<-c(1,2,3,7,11,12,13)
say("STAGE 1 done at %.2fh ; obj=%.3g ; trusted misses>2SE=%d",el(),r1$value,sum(abs(g1[trusted])/boot_sd[trusted]>2,na.rm=T))
for(i in 1:NM)say("  %-18s model=%.4f data=%.4f |g|/SE=%.2f %s",MN[i],mm1[i],md[i],abs(g1[i])/boot_sd[i],ifelse(i%in%trusted,"TRUSTED","known-miss"))

# ======= Stage 2: weight = inverse bootstrap covariance, three starts ===============
# Falls back to a diagonal weight if S_hat is too ill-conditioned
cn<-kappa(S_hat);W_hat<-if(cn>1e10){say("S_hat ill-conditioned (%.1e), diagonal fallback",cn);diag(1/pmax(diag(S_hat),1e-12))}else if(cn>1e8)solve(S_hat+1e-4*diag(diag(S_hat)))else solve(S_hat)
say("STAGE 2 (efficient W_hat, cond=%.2e), 3 starts maxit 80 ...",cn)
starts<-c(list(th_s1),lapply(1:2,function(k){set.seed(100+k);cl(pmin(pmax(th_s1*(1+runif(10,-.08,.08)),lo),hi))}))
fits<-list()
for(k in seq_along(starts)){say("  start %d/3 at %.2fh",k,el());r<-tryCatch(optim(starts[[k]],objW,W=W_hat,method="Nelder-Mead",control=list(maxit=80,reltol=1e-5)),error=function(e)NULL)
  fits[[k]]<-if(is.null(r))list(par=starts[[k]],value=1e12)else list(par=cl(r$par),value=r$value);ckpt(sprintf("stage2_start%d",k),fits[[k]]$par)}
v2<-sapply(fits,function(x)x$value);th_hat<-fits[[which.min(v2)]]$par;names(th_hat)<-PN
say("STAGE 2 done at %.2fh ; best obj=%.3g",el(),min(v2))
write_json(list(theta_hat=as.list(setNames(th_hat,PN)),stage2_obj=min(v2),sigma_cost=SIGMA_COST),file.path(SD,"Data/theta_hat_full.json"),auto_unbox=T,pretty=T,digits=6)

# ======= Standard errors (sandwich) =================================================
# G = numerical derivative of the moments in each parameter.
# Note: S_hat is already the variance of the moment means, so the extra division by N
# makes the SEs about sqrt(N) = 253 times too small (see the code review).
say("Jacobian + SEs at %.2fh ...",el())
mm_h<-mm_at(th_hat);g_h<-mm_h-md;N<-length(unique(datFf$individual_id))
G<-sapply(1:10,function(j){h<-ifelse(j%in%c(6,7),2,1e-3);pp<-th_hat;pm<-th_hat;pp[j]<-pp[j]+h;pm[j]<-pm[j]-h;(mm_at(cl(pp))-mm_at(cl(pm)))/(2*h)});colnames(G)<-PN
sens<-apply(abs(G),2,max);weak<-PN[sens<1e-3];A<-t(G)%*%W_hat%*%G;rc<-tryCatch(rcond(A),error=function(e)0)
br<-if(rc<1e-12){say("WEAK rcond=%.2e -> ginv",rc);MASS::ginv(A)}else solve(A);V<-(br%*%t(G)%*%W_hat%*%S_hat%*%W_hat%*%G%*%br)/N;se<-sqrt(pmax(diag(V),0))
# Over-identification test (same scaling issue: J is N times too large)
Jstat<-N*min(v2);dfJ<-NM-10
say("");say("=== FULL-SAMPLE RESULT (%.2fh) ===",el())
for(j in 1:10)say("  %-10s %9.4f (SE %8.4f ; sens %8.5f) %s",PN[j],th_hat[j],se[j],sens[j],ifelse(PN[j]%in%weak,"WEAK-ID",""))
mm_h2<-mm_at(th_hat);g2<-mm_h2-md;mh<-{th<-list(gamma=th_hat[1],gamma_MH=th_hat[2],phi=th_hat[3],eta_w_2=th_hat[4],eta_se=th_hat[5],S_L=th_hat[6],S_H=th_hat[7],tau=th_hat[8],delta_SE=th_hat[10]);o<-rescaleP(solve_inner_chunked(th,datFf,ext,pre=PRE,nbatch=NBATCH)$out,th_hat[9]);sum((ex*o$P_SE)[o$regime_model_SE=="micro"],na.rm=T)/sum(ex*o$P_SE,na.rm=T)}
say("");say("moment fit:")
for(i in 1:NM)say("  %-18s model=%.4f data=%.4f |g|/SE=%.2f %s",MN[i],mm_h2[i],md[i],abs(g2[i])/boot_sd[i],ifelse(i%in%trusted,"TRUSTED","known-miss"))
say("");say("overall micro share among SE=%.3f ; S_L=%.0f S_H=%.0f gap=%.0f ; tau=%.4f (SE %.4f)",mh,th_hat[6],th_hat[7],th_hat[7]-th_hat[6],th_hat[8],se[8])
say("Hansen J=%.2f (df=%d) ; weak-ID: %s",Jstat,dfJ,ifelse(length(weak),paste(weak,collapse=","),"none"))
out<-list(theta_hat=as.list(setNames(th_hat,PN)),se=as.list(setNames(se,PN)),sens=as.list(setNames(sens,PN)),weak_id=weak,rcond=rc,J=Jstat,dfJ=dfJ,sigma_cost=SIGMA_COST,micro_share=mh,model_mom=as.list(setNames(mm_h2,MN)),data_mom=as.list(setNames(md,MN)),boot_sd=as.list(setNames(boot_sd,MN)),elapsed_h=el())
write_json(out,file.path(SD,"Data/theta_hat_full.json"),auto_unbox=T,pretty=T,digits=6);writeLines(RPT,file.path(SD,"estimation_full_report.md"))
say("=== FULL-SAMPLE ESTIMATION COMPLETE (%.2fh) ===",el())
