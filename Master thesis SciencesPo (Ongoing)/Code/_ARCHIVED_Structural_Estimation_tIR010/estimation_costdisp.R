# Augmented GMM: 11 base moments + 2 micro-share-by-turnover moments (moment 1).
# Keeps S as the hours-form cost (no respec, no calibration). Trusted adds the 2 new.
SD<-"/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Structural_Estimation_tIR010"
suppressMessages(source(file.path(SD,"est_common.R"))); source(file.path(SD,"cost_dispersion.R")); suppressMessages({library(jsonlite);library(dplyr)})
.ca<-read_json(file.path(SD,"Data/calib_scalars_4state.json"));.kap<-as.numeric(.ca$calib$kappa_reel);.tIR<-as.numeric(.ca$calib$t_IR)
RPT<-c(); say<-function(...){l<-sprintf(...);cat(l,"\n");RPT<<-c(RPT,l)}; PN<-c("gamma_se","gamma_MH","phi","eta_w2","eta_se","S_L","S_H","tau","lambda_L","delta_sel")
ev<-readRDS("Data/evolution_results.rds");th5<-ev$stages[["5"]]$theta;ext<-ext_sigma(0.90);s2y<-ext$sigma_y_sq
ap<-read_json("Data/ability_params_v3.json");vo<-as.numeric(ap$scalars$varrho)
gm<-function(l,k)setNames(sapply(l,function(e){v<-e[[k]];if(is.null(v))NA else v}),sapply(l,function(e)e$cell))
muW<-gm(ap$wage_primary,"mu");sigW<-sqrt(gm(ap$wage_primary,"sigma_sq"));muSE<-gm(ap$entrepreneurial,"mu");sigSE<-sqrt(gm(ap$entrepreneurial,"sigma_SE_sq"))
set.seed(20260514);ids3<-sample(unique(wkr$individual_id),3000);wkr3<-wkr|>filter(individual_id%in%ids3);dat3<-draws|>filter(individual_id%in%ids3)|>arrange(individual_id,draw_id)
dr<-dat3$model_state%in%c("W","WW");mSi<-muSE[dat3$cell];sSi<-sigSE[dat3$cell];mWi<-muW[dat3$cell];sWi<-sigW[dat3$cell]
zr<-(dat3$log_aSE-mSi-vo*(sSi/sWi)*(dat3$log_aW-mWi))/(sSi*sqrt(1-vo^2));dat3f<-dat3;dat3f$log_aSE[dr]<-(mSi+0.23*(sSi/sWi)*(dat3$log_aW-mWi)+sSi*sqrt(1-0.23^2)*zr)[dr]
dat3f<-apply_cost_dispersion(dat3f,.kap,.tIR); .fw<-attr(dat3f,"cost_disp")$frac_micro_win
meta3<-dat3f|>left_join(wkr3|>select(individual_id,extri),by="individual_id");PRE3<-precompute_inner(dat3f,ext);ex<-meta3$extri
muY<-exp(dat3f$log_aSE+0.5*s2y)
# turnover threshold from DATA SE workers (annual = exp(log_aSE_obs)*h_pri)
seD<-wkr3|>filter(model_state=="SE",is.finite(log_aSE_obs),is.finite(h_pri),h_pri>0)|>mutate(turn=exp(log_aSE_obs)*h_pri,micro=as.numeric(regime_sub=="micro"))
TURN_THR<-median(seD$turn,na.rm=TRUE)
dlo<-with(seD,sum(extri*micro*(turn< TURN_THR))/sum(extri*(turn< TURN_THR)))
dhi<-with(seD,sum(extri*micro*(turn>=TURN_THR))/sum(extri*(turn>=TURN_THR)))
say("COST DISPERSION ON: frac SE rows micro-rate>reel-rate=%.3f (calibrated, fixed; NOT a GMM param)",.fw)
say("DATA micro share by turnover (thr=%.0f annual eur): low=%.4f high=%.4f (n_SE=%d)",TURN_THR,dlo,dhi,nrow(seD))
# augmented data-moment fn (11 base via data_moments + 2 turnover micro shares)
dmom_aug<-function(d){ b<-data_moments(d); se<-d|>filter(model_state=="SE",is.finite(log_aSE_obs),is.finite(h_pri),h_pri>0)|>mutate(turn=exp(log_aSE_obs)*h_pri,micro=as.numeric(regime_sub=="micro"))
  lo<-with(se,sum(extri*micro*(turn<TURN_THR))/max(sum(extri*(turn<TURN_THR)),1e-9)); hi<-with(se,sum(extri*micro*(turn>=TURN_THR))/max(sum(extri*(turn>=TURN_THR)),1e-9)); c(b,micro_lo=lo,micro_hi=hi) }
md<-dmom_aug(wkr3)
set.seed(20260514);B<-500;bm<-replicate(B,dmom_aug(wkr3[sample(nrow(wkr3),replace=T),]));boot_sd<-apply(bm,1,sd,na.rm=T);W0<-diag(1/pmax(apply(bm,1,var,na.rm=T),1e-12));S_hat<-cov(t(bm[,apply(bm,2,function(c)all(is.finite(c)))]))
NM<-13; mm_at<-function(par){th<-list(gamma=par[1],gamma_MH=par[2],phi=par[3],eta_w_2=par[4],eta_se=par[5],S_L=par[6],S_H=par[7],tau=par[8],delta_SE=par[10]);o<-tryCatch(solve_inner_par(th,dat3f,ext,pre=PRE3)$out,error=function(e)NULL);if(is.null(o))return(rep(NA,NM));o<-rescaleP(o,par[9])
  base<-model_moments_cc(o,meta3,cc_weights(o,meta3,1),0,0,par[10]); ann<-muY*pmax(o$h_se_in_SE,1);mic<-as.numeric(o$regime_model_SE=="micro");m<-ex*o$P_SE
  lo<-sum((m*mic)[ann<TURN_THR],na.rm=T)/max(sum(m[ann<TURN_THR],na.rm=T),1e-9);hi<-sum((m*mic)[ann>=TURN_THR],na.rm=T)/max(sum(m[ann>=TURN_THR],na.rm=T),1e-9);c(base,lo,hi)}
objW<-function(p,W){g<-mm_at(p)-md;if(any(!is.finite(g)))return(1e12);as.numeric(t(g)%*%W%*%g)};lo<-c(0.2,0,0.1,0.5,0.5,0,50,0,0.2,-1.5);hi<-c(3,15,1,3,3,400,700,1,6,0.5);cl<-function(p){p[7]<-min(max(p[7],p[6]+50),700);p}
th0<-c(th5$gamma,th5$gamma_MH,th5$phi,th5$eta_w_2,th5$eta_se,th5$S_L,th5$S_H,th5$tau,th5$lambda_L,th5$delta_sel)
say("refine warm under W0 (13 moments)..."); r1<-optim(th0,function(p){if(any(p<lo)||any(p>hi))return(1e12);objW(cl(p),W0)},method="Nelder-Mead",control=list(maxit=250,reltol=1e-5));th_s1<-cl(r1$par)
mm1<-mm_at(th_s1);g1<-mm1-md;MN<-c(MNAMES,"micro_lo_turn","micro_hi_turn");trusted<-c(1,2,3,7,11,12,13)
say("trusted {m1,m2,m3,m7,m11,micro_lo,micro_hi} misses>2SE = %d",sum(abs(g1[trusted])/boot_sd[trusted]>2,na.rm=T))
for(i in 1:NM)say("  %-16s model=%.4f data=%.4f |g|/SE=%.2f %s",MN[i],mm1[i],md[i],abs(g1[i])/boot_sd[i],ifelse(i%in%trusted,"TRUSTED","known-miss"))
cn<-kappa(S_hat);W_hat<-if(cn>1e10){quit(save="no")}else if(cn>1e8)solve(S_hat+1e-4*diag(diag(S_hat)))else solve(S_hat)
say("stage 2 (cond S_hat=%.2e)...",cn)
s2<-c(list(th_s1),lapply(1:5,function(k){set.seed(100+k);cl(pmin(pmax(th_s1*(1+runif(10,-.1,.1)),lo),hi))}));s2f<-lapply(s2,function(p){r<-tryCatch(optim(p,function(q){if(any(q<lo)||any(q>hi))return(1e12);objW(cl(q),W_hat)},method="Nelder-Mead",control=list(maxit=150,reltol=1e-5)),error=function(e)NULL);if(is.null(r))list(par=p,value=1e12)else list(par=cl(r$par),value=r$value)})
v2<-sapply(s2f,function(x)x$value);th_hat<-s2f[[which.min(v2)]]$par;names(th_hat)<-PN
write_json(list(theta_hat=as.list(setNames(th_hat,PN)),stage2_obj=min(v2)),"Data/theta_hat_costdisp.json",auto_unbox=T,pretty=T,digits=6)
mm_h<-mm_at(th_hat);g_h<-mm_h-md;N<-3000
G<-sapply(1:10,function(j){h<-1e-4;pp<-th_hat;pm<-th_hat;pp[j]<-pp[j]+h;pm[j]<-pm[j]-h;(mm_at(cl(pp))-mm_at(cl(pm)))/(2*h)});colnames(G)<-PN
sens<-apply(abs(G),2,max);weak<-PN[sens<1e-3];A<-t(G)%*%W_hat%*%G;rc<-tryCatch(rcond(A),error=function(e)0)
br<-if(rc<1e-12){say("WEAK ID rcond=%.2e -> ginv",rc);MASS::ginv(A)}else solve(A);V<-(br%*%t(G)%*%W_hat%*%S_hat%*%W_hat%*%G%*%br)/N;se<-sqrt(pmax(diag(V),0))
say("theta_hat (SE; sensitivity):"); for(j in 1:10)say("  %-10s %9.4f (SE %8.4f ; sens %8.5f) %s",PN[j],th_hat[j],se[j],sens[j],ifelse(PN[j]%in%weak,"WEAK-ID",""))
say("tau identification: OLD sens 0.036 -> NEW sens %.4f ; S_L sens %.5f ; S_H sens %.5f",sens["tau"],sens["S_L"],sens["S_H"])
out<-list(moments="11 base + micro_lo_turn + micro_hi_turn",theta_hat=as.list(setNames(th_hat,PN)),se=as.list(setNames(se,PN)),sens=as.list(setNames(sens,PN)),weak_id=weak,rcond=rc,model_mom=as.list(setNames(mm_h,MN)),data_mom=as.list(setNames(md,MN)),boot_sd=as.list(setNames(boot_sd,MN)))
write_json(out,"Data/theta_hat_costdisp.json",auto_unbox=T,pretty=T,digits=6);oh<-rescaleP(solve_inner_par(list(gamma=th_hat[1],gamma_MH=th_hat[2],phi=th_hat[3],eta_w_2=th_hat[4],eta_se=th_hat[5],S_L=th_hat[6],S_H=th_hat[7],tau=th_hat[8],delta_SE=th_hat[10]),dat3f,ext,pre=PRE3)$out,th_hat[9]);mh<-oh$regime_model_SE=="micro";mm<-ex*oh$P_SE;say("FINAL overall micro share among SE = %.3f ; S_L=%.0f S_H=%.0f gap=%.0f (was 210/346/136)",sum((mm*mh),na.rm=T)/sum(mm,na.rm=T),th_hat[6],th_hat[7],th_hat[7]-th_hat[6])
writeLines(RPT,file.path(SD,"estimation_costdisp_report.md"));cat("\n=== COST-DISPERSION ESTIMATION COMPLETE ===\n")
