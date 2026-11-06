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
a<-read_json("Data/theta_hat_aug.json")$theta_hat;PN<-c("gamma_se","gamma_MH","phi","eta_w2","eta_se","S_L","S_H","tau","lambda_L","delta_sel");p0<-sapply(PN,function(n)as.numeric(a[[n]]))
# DATA overall micro share among SE
seD<-wkr3|>filter(model_state=="SE",is.finite(regime_sub))|>mutate(micro=as.numeric(regime_sub=="micro"))
dmic<-with(seD,sum(extri*micro)/sum(extri)); cat(sprintf("DATA overall micro share among SE = %.3f (sector: goods .208 serv .227 lib .189)\n",dmic))
mm6_7<-function(par,dd,PRE){th<-list(gamma=par[1],gamma_MH=par[2],phi=par[3],eta_w_2=par[4],eta_se=par[5],S_L=par[6],S_H=par[7],tau=par[8],delta_SE=par[10]);o<-rescaleP(solve_inner_par(th,dd,ext,pre=PRE)$out,par[9]);b<-model_moments_cc(o,meta3,cc_weights(o,meta3,1),0,0,par[10]);mic<-o$regime_model_SE=="micro";c(m6=b[6],m7=b[7],micro=sum((ex*o$P_SE)[mic],na.rm=T)/sum(ex*o$P_SE,na.rm=T))}
dd<-apply_cost_dispersion(dat3b,kap,tIR,sigma_cost=0.10);PRE<-precompute_inner(dd,ext)
# (1) m6-m7 separation: d(m6-m7)/d(S_gap) vs d/d(tau)
gp<-function(j,h){pp<-p0;pm<-p0;pp[j]<-pp[j]+h;pm[j]<-pm[j]-h;v1<-mm6_7(pp,dd,PRE);v2<-mm6_7(pm,dd,PRE);(v1-v2)/(2*h)}
gSH<-gp(7,5);gSL<-gp(6,5);ggap<-(gSH-gSL)/2;gtau<-gp(8,0.01)
cat(sprintf("\nSEPARATION CHECK: d(m6-m7)/d(S_gap)=%+.5f  vs  d(m6-m7)/d(tau)=%+.5f  (want gap>>tau)\n",ggap["m6"]-ggap["m7"],gtau["m6"]-gtau["m7"]))
cat(sprintf("  for context d(micro)/d(S_gap)=%+.5f  d(micro)/d(tau)=%+.5f\n",ggap["micro"],gtau["micro"]))
# (2) calibrate sigma_cost to overall micro share ~ data
cat("\nsigma_cost sweep -> overall micro share (at aug theta):\n")
for(s in c(0.03,0.05,0.07,0.10)){dds<-apply_cost_dispersion(dat3b,kap,tIR,sigma_cost=s);PREs<-precompute_inner(dds,ext);v<-mm6_7(p0,dds,PREs);cat(sprintf("  sigma_cost=%.2f -> micro=%.3f\n",s,v["micro"]))}
