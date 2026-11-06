SD<-getwd(); suppressMessages(source(file.path(SD,"est_common.R"))); source(file.path(SD,"cost_dispersion.R"))
suppressMessages({library(jsonlite);library(dplyr)})
ca<-read_json("Data/calib_scalars_4state.json");cb<-ca$calib;tIR<-as.numeric(cb$t_IR);kap<-as.numeric(cb$kappa_reel)
th<-read_json("Data/theta_hat_aug.json")$theta_hat;PN<-c("gamma_se","gamma_MH","phi","eta_w2","eta_se","S_L","S_H","tau","lambda_L","delta_sel")
tv<-sapply(PN,function(n)as.numeric(th[[n]]));ext<-ext_sigma(0.90);s2y<-ext$sigma_y_sq
ap<-read_json("Data/ability_params_v3.json");vo<-as.numeric(ap$scalars$varrho)
gm<-function(l,k)setNames(sapply(l,function(e){v<-e[[k]];if(is.null(v))NA else v}),sapply(l,function(e)e$cell))
muW<-gm(ap$wage_primary,"mu");sigW<-sqrt(gm(ap$wage_primary,"sigma_sq"));muSE<-gm(ap$entrepreneurial,"mu");sigSE<-sqrt(gm(ap$entrepreneurial,"sigma_SE_sq"))
set.seed(20260514);ids3<-sample(unique(wkr$individual_id),3000);wkr3<-wkr|>filter(individual_id%in%ids3);dat3<-draws|>filter(individual_id%in%ids3)|>arrange(individual_id,draw_id)
dr<-dat3$model_state%in%c("W","WW");mSi<-muSE[dat3$cell];sSi<-sigSE[dat3$cell];mWi<-muW[dat3$cell];sWi<-sigW[dat3$cell]
zr<-(dat3$log_aSE-mSi-vo*(sSi/sWi)*(dat3$log_aW-mWi))/(sSi*sqrt(1-vo^2));dat3f<-dat3;dat3f$log_aSE[dr]<-(mSi+0.23*(sSi/sWi)*(dat3$log_aW-mWi)+sSi*sqrt(1-0.23^2)*zr)[dr]
ex<-(dat3f|>left_join(wkr3|>select(individual_id,extri),by="individual_id"))$extri; muY<-exp(dat3f$log_aSE+0.5*s2y)
thl<-list(gamma=tv[1],gamma_MH=tv[2],phi=tv[3],eta_w_2=tv[4],eta_se=tv[5],S_L=tv[6],S_H=tv[7],tau=tv[8],delta_SE=tv[10])
prof<-function(o){mic<-o$regime_model_SE=="micro";m<-ex*o$P_SE;qy<-cut(muY,quantile(muY[m>0],c(0,.25,.5,.75,1),na.rm=T),include.lowest=T,labels=F)
  sh<-sapply(1:4,function(b){k<-qy==b&is.finite(qy);sum((m*mic)[k],na.rm=T)/sum(m[k],na.rm=T)});c(sh,overall=sum((m*mic),na.rm=T)/sum(m,na.rm=T))}
# BASELINE (no dispersion)
PRE0<-precompute_inner(dat3f,ext);o0<-rescaleP(solve_inner_par(thl,dat3f,ext,pre=PRE0)$out,tv[9]);p0<-prof(o0)
# WITH cost dispersion
dat3d<-apply_cost_dispersion(dat3f,kap,tIR);fw<-attr(dat3d,"cost_disp")$frac_micro_win
PRE1<-precompute_inner(dat3d,ext);o1<-rescaleP(solve_inner_par(thl,dat3d,ext,pre=PRE1)$out,tv[9]);p1<-prof(o1)
cat(sprintf("frac of SE rows where micro rate now beats reel rate: %.3f (was 0.000)\n",fw))
cat(sprintf("micro share by muY-Q   BASELINE: %.3f %.3f %.3f %.3f (overall %.3f)\n",p0[1],p0[2],p0[3],p0[4],p0[5]))
cat(sprintf("micro share by muY-Q   +DISPERS: %.3f %.3f %.3f %.3f (overall %.3f)  <- flips to DECREASING?\n",p1[1],p1[2],p1[3],p1[4],p1[5]))
# S sensitivity: does micro now respond LESS to the S gap (i.e. S no longer load-bearing)?
gapfn<-function(dd,pre){thg<-thl;thg$S_H<-tv[7]+100;og<-rescaleP(solve_inner_par(thg,dd,ext,pre=pre)$out,tv[9]);prof(og)[5]}
d0<-gapfn(dat3f,PRE0)-p0[5]; d1<-gapfn(dat3d,PRE1)-p1[5]
cat(sprintf("d(micro share)/d(S_H +100h): baseline=%.4f  +dispersion=%.4f  (smaller => S less load-bearing)\n",d0,d1))
