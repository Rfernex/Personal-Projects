SD<-getwd(); suppressMessages(source(file.path(SD,"est_common.R"))); source(file.path(SD,"cost_dispersion.R")); source(file.path(SD,"chunked_solver.R")); suppressMessages({library(jsonlite);library(dplyr)})
options(solver_ncores=4); ext<-ext_sigma(0.90); s2y<-ext$sigma_y_sq
ca<-read_json("Data/calib_scalars_4state.json");kap<-as.numeric(ca$calib$kappa_reel);tIR<-as.numeric(ca$calib$t_IR)
ap<-read_json("Data/ability_params_v3.json");vo<-as.numeric(ap$scalars$varrho)
gm<-function(l,k)setNames(sapply(l,function(e){v<-e[[k]];if(is.null(v))NA else v}),sapply(l,function(e)e$cell))
muW<-gm(ap$wage_primary,"mu");sigW<-sqrt(gm(ap$wage_primary,"sigma_sq"));muSE<-gm(ap$entrepreneurial,"mu");sigSE<-sqrt(gm(ap$entrepreneurial,"sigma_SE_sq"))
t0<-Sys.time();d<-draws|>arrange(individual_id,draw_id);dr<-d$model_state%in%c("W","WW");mSi<-muSE[d$cell];sSi<-sigSE[d$cell];mWi<-muW[d$cell];sWi<-sigW[d$cell]
zr<-(d$log_aSE-mSi-vo*(sSi/sWi)*(d$log_aW-mWi))/(sSi*sqrt(1-vo^2));d$log_aSE[dr]<-(mSi+0.23*(sSi/sWi)*(d$log_aW-mWi)+sSi*sqrt(1-0.23^2)*zr)[dr]
d<-apply_cost_dispersion(d,kap,tIR,sigma_cost=0.05);PRE<-precompute_inner(d,ext);tf<-as.numeric(Sys.time()-t0,units="secs")
thl<-list(gamma=1.49,gamma_MH=11.6,phi=0.758,eta_w_2=1.85,eta_se=1.90,S_L=195,S_H=360,tau=0.069,delta_SE=-0.407)
t1<-Sys.time();o<-solve_inner_chunked(thl,d,ext,pre=PRE,nbatch=10);ts<-as.numeric(Sys.time()-t1,units="secs")
cat(sprintf("frame build=%.0fs ; one full-sample solve=%.0fs\n",tf,ts))
cat(sprintf("sweep = 2 frames + ~22 solves => ~%.1f min\n",(2*tf+22*ts)/60))
