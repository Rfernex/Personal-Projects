SD<-getwd(); suppressMessages(source(file.path(SD,"est_common.R"))); source(file.path(SD,"cost_dispersion.R")); suppressMessages({library(jsonlite);library(dplyr)})
ca<-read_json("Data/calib_scalars_4state.json");cb<-ca$calib;tIR<-as.numeric(cb$t_IR);kap<-as.numeric(cb$kappa_reel)
ap<-read_json("Data/ability_params_v3.json");vo<-as.numeric(ap$scalars$varrho)
gm<-function(l,k)setNames(sapply(l,function(e){v<-e[[k]];if(is.null(v))NA else v}),sapply(l,function(e)e$cell))
muW<-gm(ap$wage_primary,"mu");sigW<-sqrt(gm(ap$wage_primary,"sigma_sq"));muSE<-gm(ap$entrepreneurial,"mu");sigSE<-sqrt(gm(ap$entrepreneurial,"sigma_SE_sq"))
set.seed(20260514);ids3<-sample(unique(wkr$individual_id),3000);wkr3<-wkr|>filter(individual_id%in%ids3);dat3<-draws|>filter(individual_id%in%ids3)|>arrange(individual_id,draw_id)
dr<-dat3$model_state%in%c("W","WW");mSi<-muSE[dat3$cell];sSi<-sigSE[dat3$cell];mWi<-muW[dat3$cell];sWi<-sigW[dat3$cell]
zr<-(dat3$log_aSE-mSi-vo*(sSi/sWi)*(dat3$log_aW-mWi))/(sSi*sqrt(1-vo^2));dat3b<-dat3;dat3b$log_aSE[dr]<-(mSi+0.23*(sSi/sWi)*(dat3$log_aW-mWi)+sSi*sqrt(1-0.23^2)*zr)[dr]
meta3<-dat3b|>left_join(wkr3|>select(individual_id,extri),by="individual_id");ex<-meta3$extri
boot_sd<-unlist(read_json("Data/theta_hat_aug.json")$boot_sd)[1:11];MN<-c("SoloSE","Dual","HybWSE","Var2job","VarSEh","mlogh_mic","mlogh_ree","mic_goods","mic_serv","mic_lib","SEearn")
a<-read_json("Data/theta_hat_aug.json")$theta_hat;PN<-c("gamma_se","gamma_MH","phi","eta_w2","eta_se","S_L","S_H","tau","lambda_L","delta_sel");p0<-sapply(PN,function(n)as.numeric(a[[n]]))
ext<-ext_sigma(0.90);dd<-apply_cost_dispersion(dat3b,kap,tIR,sigma_cost=0.07);PRE<-precompute_inner(dd,ext)
mm<-function(par){th<-list(gamma=par[1],gamma_MH=par[2],phi=par[3],eta_w_2=par[4],eta_se=par[5],S_L=par[6],S_H=par[7],tau=par[8],delta_SE=par[10]);o<-tryCatch(rescaleP(solve_inner_par(th,dd,ext,pre=PRE)$out,par[9]),error=function(e)NULL);if(is.null(o))return(rep(NA,11));setNames(model_moments_cc(o,meta3,cc_weights(o,meta3,1),0,0,par[10]),MN)}
gp<-function(j,h){pp<-p0;pm<-p0;pp[j]<-pp[j]+h;pm[j]<-pm[j]-h;(mm(pp)-mm(pm))/(2*h)}
gtau<-gp(8,0.02);ggap<-(gp(7,5)-gp(6,5))/2
sec<-c("mic_goods","mic_serv","mic_lib");st<-gtau[sec];sg<-ggap[sec]
cat(sprintf("calibrated sigma_cost=0.07 ; rho_m ordering goods<serv<BNC (0.067<0.105<0.144)\n"))
cat(sprintf("d(sector micro)/dtau  : goods=%+.4f serv=%+.4f lib=%+.4f   (graded?)\n",st[1],st[2],st[3]))
cat(sprintf("d(sector micro)/dSgap : goods=%+.4f serv=%+.4f lib=%+.4f   (flat?)\n",sg[1],sg[2],sg[3]))
nrm<-function(v)v/sqrt(sum(v^2));cat(sprintf("\nshape of sector response (normalized): tau=[%.2f %.2f %.2f]  Sgap=[%.2f %.2f %.2f]\n",nrm(st)[1],nrm(st)[2],nrm(st)[3],nrm(sg)[1],nrm(sg)[2],nrm(sg)[3]))
cat(sprintf("cosine of the 3-sector response vectors (tau vs Sgap): %.3f  (low => sector pattern separates them)\n",sum(nrm(st)*nrm(sg))))
w<-1/pmax(boot_sd,1e-6);csf<-function(a,b){a<-a*w;b<-b*w;sum(a*b)/sqrt(sum(a^2)*sum(b^2))};cat(sprintf("full 11-moment tau~Sgap cosine at sigma_cost=0.07: %.3f\n",abs(csf(gtau,ggap))))
