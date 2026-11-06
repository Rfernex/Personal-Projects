SD<-"/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Structural_Estimation_tIR010"
suppressMessages(source(file.path(SD,"est_common.R"))); suppressMessages({library(jsonlite);library(dplyr)})
RPT<-c(); say<-function(...){l<-sprintf(...);cat(l,"\n");RPT<<-c(RPT,l)}; PN<-c("gamma_se","gamma_MH","phi","eta_w2","eta_se","S_L","S_H","tau","lambda_L","delta_sel")
ev<-readRDS("Data/evolution_results.rds");th5<-ev$stages[["5"]]$theta;ext<-ext_sigma(0.90)
ap<-read_json("Data/ability_params_v3.json");vo<-as.numeric(ap$scalars$varrho)
gm<-function(l,k)setNames(sapply(l,function(e){v<-e[[k]];if(is.null(v))NA else v}),sapply(l,function(e)e$cell))
muW<-gm(ap$wage_primary,"mu");sigW<-sqrt(gm(ap$wage_primary,"sigma_sq"));muSE<-gm(ap$entrepreneurial,"mu");sigSE<-sqrt(gm(ap$entrepreneurial,"sigma_SE_sq"))
set.seed(20260514);ids3<-sample(unique(wkr$individual_id),3000);wkr3<-wkr|>filter(individual_id%in%ids3);dat3<-draws|>filter(individual_id%in%ids3)|>arrange(individual_id,draw_id)
dr<-dat3$model_state%in%c("W","WW");mSi<-muSE[dat3$cell];sSi<-sigSE[dat3$cell];mWi<-muW[dat3$cell];sWi<-sigW[dat3$cell]
zr<-(dat3$log_aSE-mSi-vo*(sSi/sWi)*(dat3$log_aW-mWi))/(sSi*sqrt(1-vo^2));dat3f<-dat3;dat3f$log_aSE[dr]<-(mSi+0.23*(sSi/sWi)*(dat3$log_aW-mWi)+sSi*sqrt(1-0.23^2)*zr)[dr]
meta3<-dat3f|>left_join(wkr3|>select(individual_id,extri),by="individual_id");PRE3<-precompute_inner(dat3f,ext)
md3<-data_moments(wkr3);set.seed(20260514);B<-500;bm<-replicate(B,data_moments(wkr3[sample(nrow(wkr3),replace=T),]));boot_sd<-apply(bm,1,sd,na.rm=T);W0<-diag(1/pmax(apply(bm,1,var,na.rm=T),1e-12));S_hat<-cov(t(bm[,apply(bm,2,function(c)all(is.finite(c)))]))
nP<-10;mm_at<-function(par){th<-list(gamma=par[1],gamma_MH=par[2],phi=par[3],eta_w_2=par[4],eta_se=par[5],S_L=par[6],S_H=par[7],tau=par[8],delta_SE=par[10]);o<-tryCatch(solve_inner_par(th,dat3f,ext,pre=PRE3)$out,error=function(e)NULL);if(is.null(o))return(rep(NA,11));o<-rescaleP(o,par[9]);model_moments_cc(o,meta3,cc_weights(o,meta3,1),0,0,par[10])}
objW<-function(p,W){g<-mm_at(p)-md3;if(any(!is.finite(g)))return(1e12);as.numeric(t(g)%*%W%*%g)};lo<-c(0.2,0,0.1,0.5,0.5,0,50,0,0.2,-1.5);hi<-c(3,15,1,3,3,400,700,1,6,0.5);cl<-function(p){p[7]<-min(max(p[7],p[6]+50),700);p}
th0<-c(th5$gamma,th5$gamma_MH,th5$phi,th5$eta_w_2,th5$eta_se,th5$S_L,th5$S_H,th5$tau,th5$lambda_L,th5$delta_sel)
say("refining warm start under diagonal W0..."); r1<-optim(th0,function(p){if(any(p<lo)||any(p>hi))return(1e12);objW(cl(p),W0)},method="Nelder-Mead",control=list(maxit=200,reltol=1e-5));th_s1<-cl(r1$par)
mm1<-mm_at(th_s1);g1<-mm1-md3;trusted<-c(1,2,3,7,11);miss<-sum(abs(g1[trusted])/boot_sd[trusted]>2,na.rm=T)
say("trusted gate misses>2SE = %d",miss); if(miss>=2){writeLines(c(RPT,"[STOP] trusted gate"),file.path(SD,"estimation_real_final_report.md"));quit(save="no")}
cn<-kappa(S_hat);W_hat<-if(cn>1e10){quit(save="no")}else if(cn>1e8)solve(S_hat+1e-4*diag(diag(S_hat)))else solve(S_hat)
say("stage 2 (cond S_hat=%.2e), warm + 5 perturbed...",cn)
s2<-c(list(th_s1),lapply(1:5,function(k){set.seed(100+k);cl(pmin(pmax(th_s1*(1+runif(nP,-.1,.1)),lo),hi))}));s2f<-lapply(s2,function(p){r<-tryCatch(optim(p,function(q){if(any(q<lo)||any(q>hi))return(1e12);objW(cl(q),W_hat)},method="Nelder-Mead",control=list(maxit=120,reltol=1e-5)),error=function(e)NULL);if(is.null(r))list(par=p,value=1e12)else list(par=cl(r$par),value=r$value)})
v2<-sapply(s2f,function(x)x$value);th_hat<-s2f[[which.min(v2)]]$par;names(th_hat)<-PN
write_json(list(theta_hat=as.list(setNames(th_hat,PN)),stage2_obj=min(v2)),"Data/theta_hat_real_final.json",auto_unbox=T,pretty=T,digits=6) # PRELIM save (point estimate secured)
mm_h<-mm_at(th_hat);g_h<-mm_h-md3;N<-3000
G<-sapply(1:nP,function(j){h<-1e-4;pp<-th_hat;pm<-th_hat;pp[j]<-pp[j]+h;pm[j]<-pm[j]-h;(mm_at(cl(pp))-mm_at(cl(pm)))/(2*h)});colnames(G)<-PN
sens<-apply(abs(G),2,max);weak<-PN[sens<1e-3];A<-t(G)%*%W_hat%*%G;rc<-tryCatch(rcond(A),error=function(e)0)
if(rc<1e-12){say("WEAK ID: G'W_hat*G near-singular (rcond=%.2e) -> generalized inverse for SEs.",rc);br<-MASS::ginv(A)}else br<-solve(A)
V<-(br%*%t(G)%*%W_hat%*%S_hat%*%W_hat%*%G%*%br)/N;se<-sqrt(pmax(diag(V),0));names(se)<-PN
J<-N*as.numeric(t(g_h)%*%W_hat%*%g_h);pJ<-pchisq(J,1,lower.tail=F);onb<-PN[abs(th_hat-lo)<1e-3|abs(th_hat-hi)<1e-3];m11_ok<-abs(g_h[11])/boot_sd[11]<=2
say("theta_hat (SE; sensitivity):"); for(j in 1:nP) say("  %-10s %9.4f (SE %8.4f ; sens %8.5f) %s",PN[j],th_hat[j],se[j],sens[j],ifelse(PN[j]%in%weak,"WEAK-ID",""))
say("Hansen J=%.2f p=%.3g | m11 |g|/SE=%.2f -> %s | bounds=%s | weak-ID=%s | rcond(G'WG)=%.2e",J,pJ,abs(g_h[11])/boot_sd[11],ifelse(m11_ok,"OK","DEGRADED"),ifelse(length(onb),paste(onb,collapse=","),"none"),ifelse(length(weak),paste(weak,collapse=","),"none"),rc)
say("R-stability: R=25 only (no R=50 panel); flagged, not fabricated.")
out<-list(sample="3000 subsample",varrho=0.23,carving="trusted{1,2,3,7,11} known{4,5,6,8,9,10}",theta_hat=as.list(setNames(th_hat,PN)),se=as.list(setNames(se,PN)),J=J,p=pJ,m11_ok=m11_ok,m11_g_over_se=abs(g_h[11])/boot_sd[11],weak_id=weak,rcond_GWG=rc,bounds=onb,moments=as.list(setNames(mm_h,MNAMES)),data=as.list(setNames(md3,MNAMES)),boot_sd=as.list(setNames(boot_sd,MNAMES)),sens=as.list(setNames(sens,PN)),cond_S=cn,stage2_obj=min(v2))
write_json(out,"Data/theta_hat_real_final.json",auto_unbox=T,pretty=T,digits=6);writeLines(RPT,file.path(SD,"estimation_real_final_report.md"))
cat("\n=== ESTIMATION COMPLETE ===\n")
