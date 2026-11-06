SD<-getwd(); suppressMessages(source(file.path(SD,"est_common.R"))); source(file.path(SD,"cost_dispersion.R")); source(file.path(SD,"chunked_solver.R")); suppressMessages({library(jsonlite);library(dplyr)})
options(solver_ncores=4)
ca<-read_json("Data/calib_scalars_4state.json");kap<-as.numeric(ca$calib$kappa_reel);tIR<-as.numeric(ca$calib$t_IR)
ext<-ext_sigma(0.90);s2y<-ext$sigma_y_sq;ap<-read_json("Data/ability_params_v3.json");vo<-as.numeric(ap$scalars$varrho)
gm<-function(l,k)setNames(sapply(l,function(e){v<-e[[k]];if(is.null(v))NA else v}),sapply(l,function(e)e$cell))
muW<-gm(ap$wage_primary,"mu");sigW<-sqrt(gm(ap$wage_primary,"sigma_sq"));muSE<-gm(ap$entrepreneurial,"mu");sigSE<-sqrt(gm(ap$entrepreneurial,"sigma_SE_sq"))
th<-read_json("Data/theta_hat_full.json")$theta_hat;PN<-c("gamma_se","gamma_MH","phi","eta_w2","eta_se","S_L","S_H","tau","lambda_L","delta_sel");p<-sapply(PN,function(n)as.numeric(th[[n]]))
set.seed(20260514);ids<-sample(unique(wkr$individual_id),3000);wk3<-wkr|>filter(individual_id%in%ids);d<-draws|>filter(individual_id%in%ids)|>arrange(individual_id,draw_id)
dr<-d$model_state%in%c("W","WW");mSi<-muSE[d$cell];sSi<-sigSE[d$cell];mWi<-muW[d$cell];sWi<-sigW[d$cell]
zr<-(d$log_aSE-mSi-vo*(sSi/sWi)*(d$log_aW-mWi))/(sSi*sqrt(1-vo^2));d$log_aSE[dr]<-(mSi+0.23*(sSi/sWi)*(d$log_aW-mWi)+sSi*sqrt(1-0.23^2)*zr)[dr]
d<-apply_cost_dispersion(d,kap,tIR,sigma_cost=0.07);ex<-(d|>left_join(wk3|>select(individual_id,extri),by="individual_id"))$extri;PRE<-precompute_inner(d,ext)
dualfn<-function(gmh){pp<-p;pp[2]<-gmh;th<-list(gamma=pp[1],gamma_MH=pp[2],phi=pp[3],eta_w_2=pp[4],eta_se=pp[5],S_L=pp[6],S_H=pp[7],tau=pp[8],delta_SE=pp[10])
  o<-rescaleP(solve_inner_chunked(th,d,ext,pre=PRE,nbatch=4)$out,pp[9]);m<-ex
  ww<-sum((m*o$P_WW),na.rm=T)/sum(m,na.rm=T);wse<-sum((m*o$P_WSE),na.rm=T)/sum(m,na.rm=T);c(dual=ww+wse,WW=ww,WSE=wse)}
cat("DATA dual share (WW+WSE) = 0.0263\n")
cat("model dual share vs gamma_MH (other params at full-sample est):\n")
for(g in c(0,2,5,8,11.62,16,22)){v<-dualfn(g);cat(sprintf("  gamma_MH=%5.1f -> dual=%.3f (WW=%.3f WSE=%.3f)%s\n",g,v["dual"],v["WW"],v["WSE"],ifelse(abs(g-11.62)<0.1," <-est",""))) }
