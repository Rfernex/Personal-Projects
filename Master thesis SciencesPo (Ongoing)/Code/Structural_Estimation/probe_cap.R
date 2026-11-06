suppressMessages(source("est_common.R")); suppressMessages({library(jsonlite);library(dplyr)})
th<-read_json("Data/theta_hat_aug.json")$theta_hat;PN<-c("gamma_se","gamma_MH","phi","eta_w2","eta_se","S_L","S_H","tau","lambda_L","delta_sel")
tv<-sapply(PN,function(n)as.numeric(th[[n]]));ext<-ext_sigma(0.90);s2y<-ext$sigma_y_sq
ap<-read_json("Data/ability_params_v3.json");vo<-as.numeric(ap$scalars$varrho)
gm<-function(l,k)setNames(sapply(l,function(e){v<-e[[k]];if(is.null(v))NA else v}),sapply(l,function(e)e$cell))
muW<-gm(ap$wage_primary,"mu");sigW<-sqrt(gm(ap$wage_primary,"sigma_sq"));muSE<-gm(ap$entrepreneurial,"mu");sigSE<-sqrt(gm(ap$entrepreneurial,"sigma_SE_sq"))
set.seed(20260514);ids3<-sample(unique(wkr$individual_id),3000);wkr3<-wkr|>filter(individual_id%in%ids3);dat3<-draws|>filter(individual_id%in%ids3)|>arrange(individual_id,draw_id)
dr<-dat3$model_state%in%c("W","WW");mSi<-muSE[dat3$cell];sSi<-sigSE[dat3$cell];mWi<-muW[dat3$cell];sWi<-sigW[dat3$cell]
zr<-(dat3$log_aSE-mSi-vo*(sSi/sWi)*(dat3$log_aW-mWi))/(sSi*sqrt(1-vo^2));dat3f<-dat3;dat3f$log_aSE[dr]<-(mSi+0.23*(sSi/sWi)*(dat3$log_aW-mWi)+sSi*sqrt(1-0.23^2)*zr)[dr]
meta3<-dat3f|>left_join(wkr3|>select(individual_id,extri),by="individual_id");PRE3<-precompute_inner(dat3f,ext);ex<-meta3$extri
thl<-list(gamma=tv[1],gamma_MH=tv[2],phi=tv[3],eta_w_2=tv[4],eta_se=tv[5],S_L=tv[6],S_H=tv[7],tau=tv[8],delta_SE=tv[10])
o<-rescaleP(solve_inner_par(thl,dat3f,ext,pre=PRE3)$out,tv[9])
muY<-exp(dat3f$log_aSE+0.5*s2y); turn<-muY*pmax(o$h_se_in_SE,1); mic<-o$regime_model_SE=="micro"; m<-ex*o$P_SE
ws<-dat3f$model_state; naCap<-is.na(dat3f$bar_m)
cat(sprintf("bar_m NA for W/WW=%.3f ; for SE/WSE=%.3f  (NA -> capM=Tcap = NO ceiling)\n", mean(naCap[ws %in% c("W","WW")]), mean(naCap[ws %in% c("SE","WSE")])))
cat(sprintf("share of model micro MASS from NA-cap (W/WW counterfactual SE): %.3f\n", sum((m*mic)[naCap],na.rm=T)/sum((m*mic),na.rm=T)))
M0<-ifelse(dat3f$abatement_class %in% c(1,2),82800,ifelse(dat3f$abatement_class==3,33200,NA))
cat(sprintf("NA-cap micro: median turnover=%.0f ; mass-frac with turnover>82800 (would be INELIGIBLE)=%.3f\n", median(turn[naCap&mic],na.rm=T), sum(m[naCap&mic&turn>82800],na.rm=T)/sum(m[naCap&mic],na.rm=T)))
cat(sprintf("finite-cap micro (SE/WSE): median turnover=%.0f ; mass-frac turnover>own M0=%.3f (should be ~0)\n", median(turn[!naCap&mic],na.rm=T), sum(m[!naCap&mic&turn>M0],na.rm=T)/sum(m[!naCap&mic],na.rm=T)))
br<-cut(turn,quantile(turn[m>0],c(0,.25,.5,.75,1),na.rm=T),include.lowest=T,labels=F)
cat("micro share by turnover quartile (overall | NA-cap | finite-cap):\n")
for(b in 1:4){k<-br==b&is.finite(br);kn<-k&naCap;kf<-k&!naCap
 cat(sprintf("  Q%d: %.3f | NA-cap %.3f (mass %.2f) | finite-cap %.3f\n",b, sum((m*mic)[k],na.rm=T)/sum(m[k],na.rm=T), sum((m*mic)[kn],na.rm=T)/sum(m[kn],na.rm=T), sum(m[kn],na.rm=T)/sum(m[k],na.rm=T), sum((m*mic)[kf],na.rm=T)/sum(m[kf],na.rm=T)))}

cat("\n=========== STALENESS TEST: refresh bar_m to the re-drawn ability ===========\n")
muY_old <- exp(dat3$log_aSE + 0.5*s2y)            # original draws (pre re-draw) -> what bar_m was built on
M0_impl <- dat3$bar_m * muY_old                    # recover each worker's M0 (works for class 99 too)
muY_new <- exp(dat3f$log_aSE + 0.5*s2y)            # re-drawn ability (what muY/turnover use)
shift   <- muY_new/muY_old
cat(sprintf("re-draw muY shift (new/old) for W/WW: median=%.3f  p90=%.3f  frac>1=%.3f\n",
  median(shift[dr]), quantile(shift[dr],.9), mean(shift[dr]>1)))
barm_fresh <- M0_impl / muY_new                     # the cap that WOULD bind at the re-drawn ability
PRE3f <- PRE3; PRE3f$barM <- barm_fresh
of <- rescaleP(solve_inner_par(thl,dat3f,ext,pre=PRE3f)$out, tv[9])
turnf <- muY_new*pmax(of$h_se_in_SE,1); micf <- of$regime_model_SE=="micro"; mf <- ex*of$P_SE
brf<-cut(turnf,quantile(turnf[mf>0],c(0,.25,.5,.75,1),na.rm=T),include.lowest=T,labels=F)
cat("micro share by turnover quartile  STALE bar_m -> FRESH bar_m:\n")
for(b in 1:4){ks<-br==b&is.finite(br); kf<-brf==b&is.finite(brf)
 cat(sprintf("  Q%d: stale %.3f  ->  fresh %.3f\n", b,
  sum((m*mic)[ks],na.rm=T)/sum(m[ks],na.rm=T), sum((mf*micf)[kf],na.rm=T)/sum(mf[kf],na.rm=T)))}
cat(sprintf("frac of micro mass with turnover>own M0:  stale=%.3f  fresh=%.3f\n",
  sum(m[mic & turn>M0_impl],na.rm=T)/sum(m[mic],na.rm=T),
  sum(mf[micf & turnf>M0_impl],na.rm=T)/sum(mf[micf],na.rm=T)))
cat(sprintf("overall micro share among SE:  stale=%.3f  fresh=%.3f\n",
  sum((m*mic),na.rm=T)/sum(m,na.rm=T), sum((mf*micf),na.rm=T)/sum(mf,na.rm=T)))

cat("\n=========== MECHANISM: micro-vs-reel by ability scale muY ===========\n")
# rho_m_SE, rho_r_SE are per-worker net-income rates (micro vs reel). cap binds if optimal reel hours would push turnover>M0.
rm_SE <- PRE3$rho_m_SE; rr_SE <- PRE3$rho_r_SE
cat(sprintf("net-income rate: micro (1+tau)*rho_m vs reel rho_r  -> median (1+tau)*rho_m=%.3f  median rho_r=%.3f  frac micro-rate>reel-rate=%.3f\n",
  median((1+tv[8])*rm_SE,na.rm=T), median(rr_SE,na.rm=T), mean((1+tv[8])*rm_SE > rr_SE,na.rm=T)))
qy <- cut(muY, quantile(muY[m>0],c(0,.25,.5,.75,1),na.rm=T), include.lowest=T, labels=F)
capbind <- mic & (pmax(o$h_se_in_SE,0) >= pmin(ifelse(is.na(dat3f$bar_m),Inf,dat3f$bar_m),Inf)-1e-4)
cat("by muY quartile: micro share | cap-binding among micro | median (1+tau)rho_m | median rho_r | median realized turnover\n")
for(b in 1:4){k<-qy==b&is.finite(qy)
 cat(sprintf("  muY-Q%d: micro=%.3f | capbind=%.3f | (1+t)rm=%.3f | rr=%.3f | turn=%.0f\n", b,
  sum((m*mic)[k],na.rm=T)/sum(m[k],na.rm=T),
  sum((m*capbind)[k],na.rm=T)/max(sum((m*mic)[k],na.rm=T),1e-9),
  median(((1+tv[8])*rm_SE)[k],na.rm=T), median(rr_SE[k],na.rm=T), median(turn[k],na.rm=T)))}
cat(sprintf("\nrho_m/rho_r are CONSTANT per worker? sd within worker across draws: rm=%.2e rr=%.2e\n",
  sd(tapply(rm_SE,dat3f$individual_id,function(z)sd(z,na.rm=T)),na.rm=T), sd(tapply(rr_SE,dat3f$individual_id,function(z)sd(z,na.rm=T)),na.rm=T)))

cat("\n=========== CONFIRM: equalize S_L=S_H (kill the setup-cost asymmetry) ===========\n")
for(Seq in c(0, mean(c(tv[6],tv[7])))){
 thE<-thl; thE$S_L<-Seq; thE$S_H<-Seq
 oe<-rescaleP(solve_inner_par(thE,dat3f,ext,pre=PRE3)$out, tv[9])
 mice<-oe$regime_model_SE=="micro"; me<-ex*oe$P_SE
 sh<-sapply(1:4,function(b){k<-qy==b&is.finite(qy);sum((me*mice)[k],na.rm=T)/sum(me[k],na.rm=T)})
 cat(sprintf("  S_L=S_H=%.0f : micro by muY-Q = %.3f %.3f %.3f %.3f   (overall %.3f)\n",
   Seq, sh[1],sh[2],sh[3],sh[4], sum((me*mice),na.rm=T)/sum(me,na.rm=T)))
}
cat(sprintf("  (reference) estimated S_L=%.0f S_H=%.0f : micro by muY-Q = 0.043 0.058 0.079 0.103\n", tv[6], tv[7]))

cat("\n=========== WHICH LEVER FLIPS THE PROFILE? (re-solve, CRN preserved) ===========\n")
cat("target = DECREASING micro share across muY-Q (data: micro concentrated at low turnover)\n")
# baseline reference
cat(sprintf("  baseline (sigma=0.90, hours-form S):       %.3f %.3f %.3f %.3f\n",
  sum((m*mic)[qy==1],na.rm=T)/sum(m[qy==1],na.rm=T), sum((m*mic)[qy==2],na.rm=T)/sum(m[qy==2],na.rm=T),
  sum((m*mic)[qy==3],na.rm=T)/sum(m[qy==3],na.rm=T), sum((m*mic)[qy==4],na.rm=T)/sum(m[qy==4],na.rm=T)))
# LEVER A: hard eligibility ceiling -> cap-binders forced to reel
capM_eff <- pmin(ifelse(is.na(dat3f$bar_m),Inf, dat3f$bar_m*exp(-tv[10])), Inf)
binds <- o$h_se_in_SE >= capM_eff - 1e-4
micA <- mic & !binds
cat(sprintf("  A. hard ceiling (cap-binder->reel):        %.3f %.3f %.3f %.3f\n",
  sum((m*micA)[qy==1],na.rm=T)/sum(m[qy==1],na.rm=T), sum((m*micA)[qy==2],na.rm=T)/sum(m[qy==2],na.rm=T),
  sum((m*micA)[qy==3],na.rm=T)/sum(m[qy==3],na.rm=T), sum((m*micA)[qy==4],na.rm=T)/sum(m[qy==4],na.rm=T)))
# LEVER B: sigma = 0.80 (more weight on reel's rate advantage)
ext8<-ext_sigma(0.80); PRE8<-precompute_inner(dat3f,ext8); o8<-rescaleP(solve_inner_par(thl,dat3f,ext8,pre=PRE8)$out, tv[9])
mic8<-o8$regime_model_SE=="micro"; m8<-ex*o8$P_SE
cat(sprintf("  B. sigma=0.80 (hours-form S unchanged):     %.3f %.3f %.3f %.3f\n",
  sum((m8*mic8)[qy==1],na.rm=T)/sum(m8[qy==1],na.rm=T), sum((m8*mic8)[qy==2],na.rm=T)/sum(m8[qy==2],na.rm=T),
  sum((m8*mic8)[qy==3],na.rm=T)/sum(m8[qy==3],na.rm=T), sum((m8*mic8)[qy==4],na.rm=T)/sum(m8[qy==4],na.rm=T)))
# LEVER A+B combined
binds8 <- o8$h_se_in_SE >= capM_eff - 1e-4; micAB <- mic8 & !binds8
cat(sprintf("  A+B. hard ceiling + sigma=0.80:             %.3f %.3f %.3f %.3f\n",
  sum((m8*micAB)[qy==1],na.rm=T)/sum(m8[qy==1],na.rm=T), sum((m8*micAB)[qy==2],na.rm=T)/sum(m8[qy==2],na.rm=T),
  sum((m8*micAB)[qy==3],na.rm=T)/sum(m8[qy==3],na.rm=T), sum((m8*micAB)[qy==4],na.rm=T)/sum(m8[qy==4],na.rm=T)))

cat("\n=========== CAN AN HOURS MOMENT PIN S's LEVEL? (sensitivity test) ===========\n")
cat("perturb COMMON level (S_L,S_H both +delta, gap fixed) vs GAP (S_H only +delta)\n")
seonly <- o$regime_model_SE %in% c("micro","reel") & ex*o$P_SE>0
wmu<-function(x,w){ok<-is.finite(x)&w>0;sum(x[ok]*w[ok])/sum(w[ok])}
prof<-function(thx){ ox<-rescaleP(solve_inner_par(thx,dat3f,ext,pre=PRE3)$out,tv[9])
  micx<-ox$regime_model_SE=="micro"; wse<-ex*ox$P_SE
  hmic<-ox$regime_model_SE=="micro"; hree<-ox$regime_model_SE=="reel"
  c(microshare=sum((wse*micx),na.rm=T)/sum(wse,na.rm=T),
    mlogh_mic=wmu(log(pmax(ox$h_se_in_SE,1))[hmic], (ex*ox$P_SE)[hmic]),
    mlogh_ree=wmu(log(pmax(ox$h_se_in_SE,1))[hree], (ex*ox$P_SE)[hree]),
    medh=median(ox$h_se_in_SE[seonly],na.rm=T)) }
base<-prof(thl)
lvl <-thl; lvl$S_L<-tv[6]+100; lvl$S_H<-tv[7]+100; pl<-prof(lvl)   # +100h common level, gap fixed
gap <-thl; gap$S_H<-tv[7]+100; pg<-prof(gap)                       # +100h gap only
cat(sprintf("            micro_share  mean_logh_micro  mean_logh_reel  median_h\n"))
cat(sprintf("base        %.4f       %.4f          %.4f         %.0f\n",base[1],base[2],base[3],base[4]))
cat(sprintf("level +100h  %.4f       %.4f          %.4f         %.0f   <- does an SE-hours moment move?\n",pl[1],pl[2],pl[3],pl[4]))
cat(sprintf("gap   +100h  %.4f       %.4f          %.4f         %.0f   <- does the regime split move?\n",pg[1],pg[2],pg[3],pg[4]))
cat(sprintf("\nd(micro_share): level=%.4f  gap=%.4f   |   d(median_h): level=%.0f  gap=%.0f\n",
  pl[1]-base[1], pg[1]-base[1], pl[4]-base[4], pg[4]-base[4]))
