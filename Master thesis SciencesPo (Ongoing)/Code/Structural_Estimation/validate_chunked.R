SD<-getwd(); suppressMessages(source(file.path(SD,"est_common.R"))); source(file.path(SD,"cost_dispersion.R")); source(file.path(SD,"chunked_solver.R")); suppressMessages({library(jsonlite);library(dplyr)})
options(solver_ncores=4)
ca<-read_json("Data/calib_scalars_4state.json");kap<-as.numeric(ca$calib$kappa_reel);tIR<-as.numeric(ca$calib$t_IR)
ext<-ext_sigma(0.90);s2y<-ext$sigma_y_sq;ap<-read_json("Data/ability_params_v3.json");vo<-as.numeric(ap$scalars$varrho)
gm<-function(l,k)setNames(sapply(l,function(e){v<-e[[k]];if(is.null(v))NA else v}),sapply(l,function(e)e$cell))
muW<-gm(ap$wage_primary,"mu");sigW<-sqrt(gm(ap$wage_primary,"sigma_sq"));muSE<-gm(ap$entrepreneurial,"mu");sigSE<-sqrt(gm(ap$entrepreneurial,"sigma_SE_sq"))
mkdat<-function(d){dr<-d$model_state%in%c("W","WW");mSi<-muSE[d$cell];sSi<-sigSE[d$cell];mWi<-muW[d$cell];sWi<-sigW[d$cell]
  zr<-(d$log_aSE-mSi-vo*(sSi/sWi)*(d$log_aW-mWi))/(sSi*sqrt(1-vo^2));d$log_aSE[dr]<-(mSi+0.23*(sSi/sWi)*(d$log_aW-mWi)+sSi*sqrt(1-0.23^2)*zr)[dr]
  apply_cost_dispersion(d,kap,tIR,sigma_cost=0.07)}
thl<-list(gamma=1.21,gamma_MH=10.2,phi=0.75,eta_w_2=2.18,eta_se=1.95,S_L=201,S_H=326,tau=0.27,delta_SE=-0.53)
# ---- (1) CORRECTNESS on 3000 subsample: chunked vs unchunked ----
set.seed(20260514);ids3<-sample(unique(wkr$individual_id),3000);d3<-mkdat(draws|>filter(individual_id%in%ids3)|>arrange(individual_id,draw_id));P3<-precompute_inner(d3,ext)
ou<-solve_inner_par(thl,d3,ext,pre=P3)$out; oc<-solve_inner_chunked(thl,d3,ext,P3,nbatch=10)$out
num<-intersect(names(ou),c("V_W","V_WW","V_WSE","V_SE","h_se_in_SE","h_w1_W"))
md<-max(sapply(num,function(c)max(abs(ou[[c]]-oc[[c]]),na.rm=TRUE)))
ra<-mean(ou$regime_model_SE==oc$regime_model_SE,na.rm=TRUE)
cat(sprintf("[CORRECTNESS] rows=%d  max|chunked-unchunked| over %s = %.3e  regime agreement=%.5f\n",nrow(ou),paste(num,collapse=","),md,ra))
cat(sprintf("              VERDICT: %s\n", ifelse(md<1e-8 && ra>0.9999,"EXACT MATCH (chunking is safe)","MISMATCH -- DO NOT USE")))
# ---- (2) FULL-SAMPLE no-stall + timing: 2 chunked solves ----
cat("[FULL] building full-sample dat + pre ...\n")
dF<-mkdat(draws|>arrange(individual_id,draw_id));PF<-precompute_inner(dF,ext)
for(k in 1:2){t<-Sys.time();o<-solve_inner_chunked(thl,dF,ext,PF,nbatch=10);dt<-as.numeric(Sys.time()-t,units="secs")
  cat(sprintf("[FULL] chunked solve %d/2 COMPLETED in %.1fs  (rows=%d)\n",k,dt,nrow(o$out)))}
