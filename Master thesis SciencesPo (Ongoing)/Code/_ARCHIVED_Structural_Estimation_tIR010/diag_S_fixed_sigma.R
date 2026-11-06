SD<-getwd(); suppressMessages(source(file.path(SD,"est_common.R"))); source(file.path(SD,"cost_dispersion.R"))
suppressMessages({library(jsonlite);library(dplyr)})
ca<-read_json("Data/calib_scalars_4state.json");cb<-ca$calib;tIR<-as.numeric(cb$t_IR);kap<-as.numeric(cb$kappa_reel)
ext<-ext_sigma(0.90);s2y<-ext$sigma_y_sq;ap<-read_json("Data/ability_params_v3.json");vo<-as.numeric(ap$scalars$varrho)
gm<-function(l,k)setNames(sapply(l,function(e){v<-e[[k]];if(is.null(v))NA else v}),sapply(l,function(e)e$cell))
muW<-gm(ap$wage_primary,"mu");sigW<-sqrt(gm(ap$wage_primary,"sigma_sq"));muSE<-gm(ap$entrepreneurial,"mu");sigSE<-sqrt(gm(ap$entrepreneurial,"sigma_SE_sq"))
set.seed(20260514);ids3<-sample(unique(wkr$individual_id),3000);wkr3<-wkr|>filter(individual_id%in%ids3);dat3<-draws|>filter(individual_id%in%ids3)|>arrange(individual_id,draw_id)
dr<-dat3$model_state%in%c("W","WW");mSi<-muSE[dat3$cell];sSi<-sigSE[dat3$cell];mWi<-muW[dat3$cell];sWi<-sigW[dat3$cell]
zr<-(dat3$log_aSE-mSi-vo*(sSi/sWi)*(dat3$log_aW-mWi))/(sSi*sqrt(1-vo^2));dat3b<-dat3;dat3b$log_aSE[dr]<-(mSi+0.23*(sSi/sWi)*(dat3$log_aW-mWi)+sSi*sqrt(1-0.23^2)*zr)[dr]
meta3<-dat3b|>left_join(wkr3|>select(individual_id,extri),by="individual_id");ex<-meta3$extri;muY<-exp(dat3b$log_aSE+0.5*s2y)
seD<-wkr3|>filter(model_state=="SE",is.finite(log_aSE_obs),is.finite(h_pri),h_pri>0)|>mutate(turn=exp(log_aSE_obs)*h_pri);TURN_THR<-median(seD$turn,na.rm=T)
boot_sd<-unlist(read_json("Data/theta_hat_aug.json")$boot_sd);MN<-c("SoloSE","Dual","HybWSE","Var2job","VarSEh","mlogh_mic","mlogh_ree","mic_goods","mic_serv","mic_lib","SEearn","micro_lo","micro_hi")
dd<-apply_cost_dispersion(dat3b,kap,tIR,sigma_cost=0.10);PRE<-precompute_inner(dd,ext)   # sigma_cost FIXED
mm<-function(par){th<-list(gamma=par[1],gamma_MH=par[2],phi=par[3],eta_w_2=par[4],eta_se=par[5],S_L=par[6],S_H=par[7],tau=par[8],delta_SE=par[10])
  o<-tryCatch(rescaleP(solve_inner_par(th,dd,ext,pre=PRE)$out,par[9]),error=function(e)NULL);if(is.null(o))return(rep(NA,13))
  base<-model_moments_cc(o,meta3,cc_weights(o,meta3,1),0,0,par[10]);mic<-as.numeric(o$regime_model_SE=="micro");m<-ex*o$P_SE
  lo<-sum((m*mic)[muY*pmax(o$h_se_in_SE,1)<TURN_THR],na.rm=T)/max(sum(m[muY*pmax(o$h_se_in_SE,1)<TURN_THR],na.rm=T),1e-9)
  hi<-sum((m*mic)[muY*pmax(o$h_se_in_SE,1)>=TURN_THR],na.rm=T)/max(sum(m[muY*pmax(o$h_se_in_SE,1)>=TURN_THR],na.rm=T),1e-9);c(base,lo,hi)}
a<-read_json("Data/theta_hat_aug.json")$theta_hat;PN<-c("gamma_se","gamma_MH","phi","eta_w2","eta_se","S_L","S_H","tau","lambda_L","delta_sel");p0<-sapply(PN,function(n)as.numeric(a[[n]]))
deriv<-function(j,h){pp<-p0;pm<-p0;pp[j]<-pp[j]+h;pm[j]<-pm[j]-h;(mm(pp)-mm(pm))/(2*h)}   # PROPER steps
gT<-deriv(8,0.01); gSL<-deriv(6,5); gSH<-deriv(7,5)     # tau step 0.01 ; S steps 5 HOURS
gLevel<-(gSL+gSH)/2; gGap<-(gSH-gSL)/2
w<-1/pmax(boot_sd,1e-6); whiten<-function(g)g*w; cs<-function(a,b){a<-whiten(a);b<-whiten(b);sum(a*b)/sqrt(sum(a^2)*sum(b^2))}
sn<-function(g)max(abs(g))
cat(sprintf("PROPER-STEP sensitivities (sigma_cost FIXED at 0.10):\n  tau=%.4f  S_L=%.4f  S_H=%.4f  S_level=%.4f  S_gap=%.4f\n",sn(gT),sn(gSL),sn(gSH),sn(gLevel),sn(gGap)))
cat(sprintf("\ncollinearity |cos|:  S_L~S_H=%.3f  S_level~S_gap=%.3f  tau~S_gap=%.3f  tau~S_level=%.3f\n",abs(cs(gSL,gSH)),abs(cs(gLevel,gGap)),abs(cs(gT,gGap)),abs(cs(gT,gLevel))))
cat(sprintf("\nS_gap signature: d(micro_lo)=%+.4f d(micro_hi)=%+.4f | S_level: d(mlogh_mic)=%+.4f d(mlogh_ree)=%+.4f\n",gGap[12],gGap[13],gLevel[6],gLevel[7]))
G3<-cbind(whiten(gT),whiten(gLevel),whiten(gGap));cat(sprintf("\nrcond [tau,S_level,S_gap] (sigma_cost fixed) = %.2e\n",rcond(t(G3)%*%G3)))
