# =============================================================================
# recover_full_se.R -- compute moment fit + sandwich SEs at the recovered
# full-sample stage-2 estimate (checkpoint stage2_start2), using the chunked
# solver. Heartbeat after every Jacobian column so a stall is caught in minutes.
# =============================================================================
SD<-"/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Structural_Estimation_tIR010"
suppressMessages(source(file.path(SD,"est_common.R"))); source(file.path(SD,"cost_dispersion.R")); source(file.path(SD,"chunked_solver.R"))
suppressMessages({library(jsonlite);library(dplyr)})
options(solver_ncores=4); NBATCH<-10
T0<-Sys.time();RPT<-c();say<-function(...){l<-sprintf(...);cat(l,"\n");flush.console();RPT<<-c(RPT,l)};el<-function()as.numeric(Sys.time()-T0,units="hours")
PN<-c("gamma_se","gamma_MH","phi","eta_w2","eta_se","S_L","S_H","tau","lambda_L","delta_sel");MN<-c(MNAMES,"micro_lo_turn","micro_hi_turn")
ca<-read_json(file.path(SD,"Data/calib_scalars_4state.json"));kap<-as.numeric(ca$calib$kappa_reel);tIR<-as.numeric(ca$calib$t_IR)
ext<-ext_sigma(0.90);s2y<-ext$sigma_y_sq;ap<-read_json(file.path(SD,"Data/ability_params_v3.json"));vo<-as.numeric(ap$scalars$varrho)
gm<-function(l,k)setNames(sapply(l,function(e){v<-e[[k]];if(is.null(v))NA else v}),sapply(l,function(e)e$cell))
muW<-gm(ap$wage_primary,"mu");sigW<-sqrt(gm(ap$wage_primary,"sigma_sq"));muSE<-gm(ap$entrepreneurial,"mu");sigSE<-sqrt(gm(ap$entrepreneurial,"sigma_SE_sq"))
th<-read_json(file.path(SD,"Data/checkpoint_full.json"))$theta;p<-sapply(PN,function(n)as.numeric(th[[n]]))
say("recover SEs at stage2_start2 theta: tau=%.4f S_L=%.0f S_H=%.0f",p[8],p[6],p[7])
datF<-draws|>arrange(individual_id,draw_id);dr<-datF$model_state%in%c("W","WW");mSi<-muSE[datF$cell];sSi<-sigSE[datF$cell];mWi<-muW[datF$cell];sWi<-sigW[datF$cell]
zr<-(datF$log_aSE-mSi-vo*(sSi/sWi)*(datF$log_aW-mWi))/(sSi*sqrt(1-vo^2));datFf<-datF;datFf$log_aSE[dr]<-(mSi+0.23*(sSi/sWi)*(datF$log_aW-mWi)+sSi*sqrt(1-0.23^2)*zr)[dr]
datFf<-apply_cost_dispersion(datFf,kap,tIR,sigma_cost=0.07)
meta<-datFf|>left_join(wkr|>select(individual_id,extri),by="individual_id");ex<-meta$extri;muY<-exp(datFf$log_aSE+0.5*s2y)
rm(datF,zr,mSi,sSi,mWi,sWi,dr);invisible(gc())
seD<-wkr|>filter(model_state=="SE",is.finite(log_aSE_obs),is.finite(h_pri),h_pri>0)|>mutate(turn=exp(log_aSE_obs)*h_pri);TURN_THR<-median(seD$turn,na.rm=T)
dmom<-function(d){b<-data_moments(d);se<-d|>filter(model_state=="SE",is.finite(log_aSE_obs),is.finite(h_pri),h_pri>0)|>mutate(turn=exp(log_aSE_obs)*h_pri,micro=as.numeric(regime_sub=="micro"))
  lo<-with(se,sum(extri*micro*(turn<TURN_THR))/max(sum(extri*(turn<TURN_THR)),1e-9));hi<-with(se,sum(extri*micro*(turn>=TURN_THR))/max(sum(extri*(turn>=TURN_THR)),1e-9));c(b,micro_lo=lo,micro_hi=hi)}
md<-dmom(wkr);set.seed(20260514);B<-500;bm<-replicate(B,dmom(wkr[sample(nrow(wkr),replace=T),]));boot_sd<-apply(bm,1,sd,na.rm=T);S_hat<-cov(t(bm[,apply(bm,2,function(c)all(is.finite(c)))]))
cn<-kappa(S_hat);W_hat<-if(cn>1e10)diag(1/pmax(diag(S_hat),1e-12)) else if(cn>1e8)solve(S_hat+1e-4*diag(diag(S_hat))) else solve(S_hat)
say("data moments + bootstrap done at %.2fh",el())
mm_at<-function(par){th<-list(gamma=par[1],gamma_MH=par[2],phi=par[3],eta_w_2=par[4],eta_se=par[5],S_L=par[6],S_H=par[7],tau=par[8],delta_SE=par[10])
  o<-tryCatch(solve_inner_chunked(th,datFf,ext,pre=PRE,nbatch=NBATCH)$out,error=function(e)NULL);if(is.null(o))return(rep(NA,13));o<-rescaleP(o,par[9])
  base<-model_moments_cc(o,meta,cc_weights(o,meta,1),0,0,par[10]);ann<-muY*pmax(o$h_se_in_SE,1);mic<-as.numeric(o$regime_model_SE=="micro");m<-ex*o$P_SE
  lo<-sum((m*mic)[ann<TURN_THR],na.rm=T)/max(sum(m[ann<TURN_THR],na.rm=T),1e-9);hi<-sum((m*mic)[ann>=TURN_THR],na.rm=T)/max(sum(m[ann>=TURN_THR],na.rm=T),1e-9);c(base,lo,hi)}
PRE<-precompute_inner(datFf,ext);say("precompute done at %.2fh ; computing moment fit ...",el())
mm_h<-mm_at(p);say("moment fit done at %.2fh",el())
cl<-function(q){q[7]<-min(max(q[7],q[6]+50),700);q}
G<-matrix(NA,13,10,dimnames=list(MN,PN))
for(j in 1:10){h<-ifelse(j%in%c(6,7),2,1e-3);pp<-p;pm<-p;pp[j]<-pp[j]+h;pm[j]<-pm[j]-h;G[,j]<-(mm_at(cl(pp))-mm_at(cl(pm)))/(2*h)
  write_json(list(tag=sprintf("jac%d",j),elapsed_h=el()),file.path(SD,"Data/recover_heartbeat.json"),auto_unbox=T);say("[jac %d/10] done at %.2fh",j,el())}
N<-length(unique(datFf$individual_id));sens<-apply(abs(G),2,max);weak<-PN[sens<1e-3];A<-t(G)%*%W_hat%*%G;rc<-tryCatch(rcond(A),error=function(e)0)
br<-if(rc<1e-12){say("WEAK rcond=%.2e -> ginv",rc);MASS::ginv(A)}else solve(A);V<-(br%*%t(G)%*%W_hat%*%S_hat%*%W_hat%*%G%*%br)/N;se<-sqrt(pmax(diag(V),0))
g_h<-mm_h-md;Jstat<-N*as.numeric(t(g_h)%*%W_hat%*%g_h);dfJ<-13-10
mh<-{th<-list(gamma=p[1],gamma_MH=p[2],phi=p[3],eta_w_2=p[4],eta_se=p[5],S_L=p[6],S_H=p[7],tau=p[8],delta_SE=p[10]);o<-rescaleP(solve_inner_chunked(th,datFf,ext,pre=PRE,nbatch=NBATCH)$out,p[9]);sum((ex*o$P_SE)[o$regime_model_SE=="micro"],na.rm=T)/sum(ex*o$P_SE,na.rm=T)}
say("");say("=== FULL-SAMPLE RESULT (recovered, %.2fh) ===",el())
for(j in 1:10)say("  %-10s %9.4f (SE %8.4f ; sens %8.5f) %s",PN[j],p[j],se[j],sens[j],ifelse(PN[j]%in%weak,"WEAK-ID",""))
say("");say("moment fit:");for(i in 1:13)say("  %-18s model=%.4f data=%.4f |g|/SE=%.2f",MN[i],mm_h[i],md[i],abs(mm_h[i]-md[i])/boot_sd[i])
say("");say("overall micro share among SE=%.3f ; gap S_H-S_L=%.0f ; Hansen J=%.1f (df=%d)",mh,p[7]-p[6],Jstat,dfJ)
out<-list(theta_hat=as.list(setNames(p,PN)),se=as.list(setNames(se,PN)),sens=as.list(setNames(sens,PN)),weak_id=weak,rcond=rc,J=Jstat,dfJ=dfJ,sigma_cost=0.07,micro_share=mh,source="stage2_start2 (starts 1&2 converged; start 3 stalled)",model_mom=as.list(setNames(mm_h,MN)),data_mom=as.list(setNames(md,MN)),boot_sd=as.list(setNames(boot_sd,MN)))
write_json(out,file.path(SD,"Data/theta_hat_full.json"),auto_unbox=T,pretty=T,digits=6);writeLines(RPT,file.path(SD,"recover_full_report.md"))
say("=== RECOVERY COMPLETE (%.2fh) ===",el())
