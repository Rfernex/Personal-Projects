SD<-getwd(); suppressMessages(source(file.path(SD,"est_common.R"))); source(file.path(SD,"cost_dispersion.R"))
suppressMessages({library(jsonlite);library(dplyr)})
ca<-read_json("Data/calib_scalars_4state.json");cb<-ca$calib;tIR<-as.numeric(cb$t_IR);kap<-as.numeric(cb$kappa_reel)
ext<-ext_sigma(0.90);s2y<-ext$sigma_y_sq
ap<-read_json("Data/ability_params_v3.json");vo<-as.numeric(ap$scalars$varrho)
gm<-function(l,k)setNames(sapply(l,function(e){v<-e[[k]];if(is.null(v))NA else v}),sapply(l,function(e)e$cell))
muW<-gm(ap$wage_primary,"mu");sigW<-sqrt(gm(ap$wage_primary,"sigma_sq"));muSE<-gm(ap$entrepreneurial,"mu");sigSE<-sqrt(gm(ap$entrepreneurial,"sigma_SE_sq"))
set.seed(20260514);ids3<-sample(unique(wkr$individual_id),3000);wkr3<-wkr|>filter(individual_id%in%ids3);dat3<-draws|>filter(individual_id%in%ids3)|>arrange(individual_id,draw_id)
dr<-dat3$model_state%in%c("W","WW");mSi<-muSE[dat3$cell];sSi<-sigSE[dat3$cell];mWi<-muW[dat3$cell];sWi<-sigW[dat3$cell]
zr<-(dat3$log_aSE-mSi-vo*(sSi/sWi)*(dat3$log_aW-mWi))/(sSi*sqrt(1-vo^2));dat3b<-dat3;dat3b$log_aSE[dr]<-(mSi+0.23*(sSi/sWi)*(dat3$log_aW-mWi)+sSi*sqrt(1-0.23^2)*zr)[dr]
meta3<-dat3b|>left_join(wkr3|>select(individual_id,extri),by="individual_id");ex<-meta3$extri;muY<-exp(dat3b$log_aSE+0.5*s2y)
seD<-wkr3|>filter(model_state=="SE",is.finite(log_aSE_obs),is.finite(h_pri),h_pri>0)|>mutate(turn=exp(log_aSE_obs)*h_pri);TURN_THR<-median(seD$turn,na.rm=T)
boot_sd<-unlist(read_json("Data/theta_hat_aug.json")$boot_sd)
PN<-c("gamma_se","gamma_MH","phi","eta_w2","eta_se","S_L","S_H","tau","lambda_L","delta_sel","sigma_cost")
MN<-c("SoloSE","Dual","HybWSE","Var2job","VarSEh","mlogh_mic","mlogh_ree","mic_goods","mic_serv","mic_lib","SEearn","micro_lo","micro_hi")
# moment fn: par[1:10] structural, par[11]=sigma_cost. PRE passed in (depends only on sigma_cost).
mm<-function(par,PRE,datd){th<-list(gamma=par[1],gamma_MH=par[2],phi=par[3],eta_w_2=par[4],eta_se=par[5],S_L=par[6],S_H=par[7],tau=par[8],delta_SE=par[10])
  o<-tryCatch(rescaleP(solve_inner_par(th,datd,ext,pre=PRE)$out,par[9]),error=function(e)NULL); if(is.null(o))return(rep(NA,13))
  base<-model_moments_cc(o,meta3,cc_weights(o,meta3,1),0,0,par[10]);mic<-as.numeric(o$regime_model_SE=="micro");m<-ex*o$P_SE
  lo<-sum((m*mic)[muY*pmax(o$h_se_in_SE,1)<TURN_THR],na.rm=T)/max(sum(m[muY*pmax(o$h_se_in_SE,1)<TURN_THR],na.rm=T),1e-9)
  hi<-sum((m*mic)[muY*pmax(o$h_se_in_SE,1)>=TURN_THR],na.rm=T)/max(sum(m[muY*pmax(o$h_se_in_SE,1)>=TURN_THR],na.rm=T),1e-9);c(base,lo,hi)}
buildPRE<-function(sig){dd<-apply_cost_dispersion(dat3b,kap,tIR,sigma_cost=sig);list(pre=precompute_inner(dd,ext),dd=dd)}
a<-read_json("Data/theta_hat_aug.json")$theta_hat;p0<-c(sapply(PN[1:10],function(n)as.numeric(a[[n]])),0.10);names(p0)<-PN
B0<-buildPRE(p0[11]);mic0<-{th<-list(gamma=p0[1],gamma_MH=p0[2],phi=p0[3],eta_w_2=p0[4],eta_se=p0[5],S_L=p0[6],S_H=p0[7],tau=p0[8],delta_SE=p0[10]);o<-rescaleP(solve_inner_par(th,B0$dd,ext,pre=B0$pre)$out,p0[9]);sum((ex*o$P_SE)[o$regime_model_SE=="micro"],na.rm=T)/sum(ex*o$P_SE,na.rm=T)}
cat(sprintf("candidate point: aug theta + sigma_cost=0.10 ; overall micro share=%.3f ; TURN_THR=%.0f\n",mic0,TURN_THR))
# Jacobian (central diff). structural params use PRE B0; sigma_cost recomputes PRE.
hstep<-c(rep(0.01,10),0.01);G<-matrix(NA,13,11,dimnames=list(MN,PN))
for(j in 1:10){pp<-p0;pm<-p0;pp[j]<-pp[j]+hstep[j];pm[j]<-pm[j]-hstep[j];G[,j]<-(mm(pp,B0$pre,B0$dd)-mm(pm,B0$pre,B0$dd))/(2*hstep[j])}
Bp<-buildPRE(p0[11]+hstep[11]);Bm<-buildPRE(p0[11]-hstep[11]);G[,11]<-(mm(p0,Bp$pre,Bp$dd)-mm(p0,Bm$pre,Bm$dd))/(2*hstep[11])
W<-diag(1/pmax(boot_sd,1e-6)^2);Gw<-diag(sqrt(diag(W)))%*%G   # whitened jacobian
sens<-apply(abs(G),2,max);cat("\nmax |sensitivity| per param:\n");for(j in 1:11)cat(sprintf("  %-10s %.5f\n",PN[j],sens[j]))
cosang<-function(i,j){a<-Gw[,i];b<-Gw[,j];sum(a*b)/(sqrt(sum(a^2))*sqrt(sum(b^2)))}
cat("\ncollinearity (|cosine| of whitened sensitivity vectors; ~1 => not separable):\n")
for(pr in list(c("tau","sigma_cost"),c("sigma_cost","S_L"),c("sigma_cost","S_H"),c("S_L","S_H"),c("tau","S_L"),c("tau","S_H")))
  cat(sprintf("  %-22s |cos|=%.3f\n",paste(pr,collapse=" ~ "),abs(cosang(which(PN==pr[1]),which(PN==pr[2])))))
cat("\nsignature on micro-share block (sensitivity of each moment to tau vs sigma_cost):\n")
for(mm_n in c("mic_goods","mic_serv","mic_lib","micro_lo","micro_hi")) cat(sprintf("  %-9s  d/dtau=%+.4f   d/dsigma_cost=%+.4f\n",mm_n,G[mm_n,"tau"],G[mm_n,"sigma_cost"]))
cat(sprintf("\n  LEVEL loading (micro_lo+micro_hi):  tau=%+.4f  sigma_cost=%+.4f\n",G["micro_lo","tau"]+G["micro_hi","tau"],G["micro_lo","sigma_cost"]+G["micro_hi","sigma_cost"]))
cat(sprintf("  SLOPE loading (micro_lo-micro_hi):  tau=%+.4f  sigma_cost=%+.4f\n",G["micro_lo","tau"]-G["micro_hi","tau"],G["micro_lo","sigma_cost"]-G["micro_hi","sigma_cost"]))
sub<-c("tau","sigma_cost","S_L","S_H");A_sub<-t(Gw[,sub])%*%Gw[,sub]
cat(sprintf("\nrcond G'WG: all 11 params=%.2e ; without sigma_cost (10)=%.2e ; [tau,sigma_cost,S_L,S_H] sub-block=%.2e\n",
  rcond(t(Gw)%*%Gw),rcond(t(Gw[,1:10])%*%Gw[,1:10]),rcond(A_sub)))
