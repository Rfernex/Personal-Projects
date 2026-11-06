SD<-getwd(); suppressMessages(source(file.path(SD,"est_common.R"))); suppressMessages({library(jsonlite);library(dplyr)})
ap<-read_json("Data/ability_params_v3.json");vo<-as.numeric(ap$scalars$varrho)
gm<-function(l,k)setNames(sapply(l,function(e){v<-e[[k]];if(is.null(v))NA else v}),sapply(l,function(e)e$cell))
muW<-gm(ap$wage_primary,"mu");sigW<-sqrt(gm(ap$wage_primary,"sigma_sq"));muSE<-gm(ap$entrepreneurial,"mu");sigSE<-sqrt(gm(ap$entrepreneurial,"sigma_SE_sq"))
set.seed(20260514);ids3<-sample(unique(wkr$individual_id),3000);wkr3<-wkr|>filter(individual_id%in%ids3);dat3<-draws|>filter(individual_id%in%ids3)|>arrange(individual_id,draw_id)
dr<-dat3$model_state%in%c("W","WW");mSi<-muSE[dat3$cell];sSi<-sigSE[dat3$cell];mWi<-muW[dat3$cell];sWi<-sigW[dat3$cell]
zr<-(dat3$log_aSE-mSi-vo*(sSi/sWi)*(dat3$log_aW-mWi))/(sSi*sqrt(1-vo^2));dat3b<-dat3;dat3b$log_aSE[dr]<-(mSi+0.23*(sSi/sWi)*(dat3$log_aW-mWi)+sSi*sqrt(1-0.23^2)*zr)[dr]
meta3<-dat3b|>left_join(wkr3|>select(individual_id,extri),by="individual_id");ex<-meta3$extri
boot_sd<-unlist(read_json("Data/theta_hat_aug.json")$boot_sd)[1:11]
a<-read_json("Data/theta_hat_aug.json")$theta_hat;PN<-c("gamma_se","gamma_MH","phi","eta_w2","eta_se","S_L","S_H","tau","lambda_L","delta_sel");p0<-sapply(PN,function(n)as.numeric(a[[n]]))
MN<-c("SoloSE","Dual","HybWSE","Var2job","VarSEh","mlogh_mic","mlogh_ree","mic_goods","mic_serv","mic_lib","SEearn")
for(sig in c(0.90,0.70)){
 ext<-ext_sigma(sig);PRE<-precompute_inner(dat3b,ext)
 mm<-function(par){th<-list(gamma=par[1],gamma_MH=par[2],phi=par[3],eta_w_2=par[4],eta_se=par[5],S_L=par[6],S_H=par[7],tau=par[8],delta_SE=par[10]);o<-tryCatch(rescaleP(solve_inner_par(th,dat3b,ext,pre=PRE)$out,par[9]),error=function(e)NULL);if(is.null(o))return(rep(NA,11));setNames(model_moments_cc(o,meta3,cc_weights(o,meta3,1),0,0,par[10]),MN)}
 gp<-function(j,h){pp<-p0;pm<-p0;pp[j]<-pp[j]+h;pm[j]<-pm[j]-h;(mm(pp)-mm(pm))/(2*h)}
 gSL<-gp(6,5);gSH<-gp(7,5);gtau<-gp(8,0.01);ggap<-(gSH-gSL)/2
 w<-1/pmax(boot_sd,1e-6);cs<-function(a,b){a<-a*w;b<-b*w;sum(a*b)/sqrt(sum(a^2)*sum(b^2))}
 cat(sprintf("\n===== sigma=%.2f =====\n",sig))
 cat(sprintf("hours channel:  d(m6 micro-hrs)/dS_L=%+.5f   d(m7 reel-hrs)/dS_H=%+.5f  (bigger => S pins via hours)\n",gSL["mlogh_mic"],gSH["mlogh_ree"]))
 cat(sprintf("max|sens| S_L=%.4f S_H=%.4f tau=%.4f | collinearity |cos|: S_L~S_H=%.3f  tau~S_gap=%.3f\n",max(abs(gSL)),max(abs(gSH)),max(abs(gtau)),abs(cs(gSL,gSH)),abs(cs(gtau,ggap))))
 cat(sprintf("cross-sector signature (the draft's separation):\n  d(mic)/dtau   goods=%+.4f serv=%+.4f lib=%+.4f  (graded by rho_m?)\n",gtau["mic_goods"],gtau["mic_serv"],gtau["mic_lib"]))
 cat(sprintf("  d(mic)/dS_gap goods=%+.4f serv=%+.4f lib=%+.4f  (flat across sectors?)\n",ggap["mic_goods"],ggap["mic_serv"],ggap["mic_lib"]))
}
