# ==== Structural Estimation — Step 11: SOFT choice-consistent imputation =======
# Re-weights each worker's R ability draws by the LIKELIHOOD of their observed
# choice (self-normalized logit prob), tempered by lambda in [0,1]:
#     wt_ir = P(observed state | a^W_i, a^SE_ir, theta)^lambda  (normalized over r)
#   lambda=0 -> uniform (no imputation correction);  lambda=1 -> full Bayes posterior.
# This is SOFT, not accept-reject: a wage worker with a high-a^SE draw who chose W
# by logit noise keeps weight on that draw, so the model is NOT forced to classify
# everyone to their observed type. All 11 moments and the sorting diagnostic use wt.
# Built on the same data/moments/solver as step7/step10. Output: plots + tables.
# =============================================================================
if (!require("pacman")) install.packages("pacman")
pacman::p_load(arrow, dplyr, jsonlite, statmod, randtoolbox, ggplot2, tidyr, scales)
structural_dir <- "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Structural_Estimation_tIR010"
data_dir <- file.path(structural_dir, "Data"); out_dir <- file.path(structural_dir, "Output")
source(file.path(structural_dir, "step6_inner_solver.R"))
options(solver_ncores = max(1, parallel::detectCores() - 2)); theme_set(theme_bw(11))

panel <- read_parquet(file.path(data_dir, "panel_step2_v6.parquet"))
draws <- read_parquet(file.path(data_dir, "draws_4state_v2.parquet"))
calib <- read_json(file.path(data_dir, "calib_scalars_4state.json"))$calib
s2y   <- as.numeric(read_json(file.path(data_dir, "ability_params.json"))$scalars$sigma_y_sq)
sc0   <- readRDS(file.path(data_dir, "step0_scalars_4state.rds")); gh <- statmod::gauss.quad(9,"hermite")
w1P50 <- as.numeric(calib$w_1_P50); hmedP50 <- as.numeric(calib$h_med_P50); Tend <- sc0$T

ase_obs <- draws |> group_by(individual_id) |> summarise(log_aSE_obs=first(log_aSE), .groups="drop")
wkr <- panel |> group_by(individual_id) |> arrange(date,.by_group=TRUE) |>
  summarise(model_state=as.character(first(model_state)), regime_sub=as.character(first(regime_sub)),
            constrained=first(constrained), extri=first(extri),
            h_pri=first(h_pri_ann_mean), h_sec=first(h_sec_ann_mean), .groups="drop") |>
  left_join(draws |> distinct(individual_id, abatement_class), by="individual_id") |>
  left_join(ase_obs, by="individual_id")

wmean <- function(x,w){ ok<-is.finite(x)&is.finite(w)&w>0; sum(x[ok]*w[ok])/sum(w[ok]) }
wvar  <- function(x,w){ ok<-is.finite(x)&is.finite(w)&w>0; m<-wmean(x[ok],w[ok]); sum(w[ok]*(x[ok]-m)^2)/sum(w[ok]) }
data_moments <- function(d){ W<-sum(d$extri); sh<-function(m) sum(d$extri[m])/W
  se<-d$model_state=="SE"; dual<-d$model_state %in% c("WW","WSE")
  m1<-sh(se); m2<-sh(dual); m3<-sh(d$model_state=="WSE")/m2
  cww<-d$model_state=="WW"&!is.na(d$constrained)&d$constrained==1
  m4<-wvar(log(d$h_sec[cww]),d$extri[cww]); m5<-wvar(log(d$h_pri[se]),d$extri[se])
  mic<-se&d$regime_sub=="micro"; ree<-se&d$regime_sub=="reel"
  m6<-wmean(log(d$h_pri[mic]),d$extri[mic]); m7<-wmean(log(d$h_pri[ree]),d$extri[ree])
  msec<-function(k){ sk<-se&!is.na(d$abatement_class)&d$abatement_class==k; den<-sum(d$extri[sk])
    if(!is.finite(den)||den==0) return(NA_real_); sum(d$extri[sk&d$regime_sub=="micro"],na.rm=TRUE)/den }
  c(m1,m2,m3,m4,m5,m6,m7,msec(1),msec(2),msec(3),wmean(d$log_aSE_obs[se],d$extri[se])) }
m_data <- data_moments(wkr)
MNAMES <- c("SE share","dual share","WSE/dual","var.logh2(cWW)","var.logh(SE)",
            "meanlogh(mic)","meanlogh(reel)","micro.s1","micro.s2","micro.s3","mean.logy_SE")

set.seed(20260514); B<-150
bm <- replicate(B, data_moments(wkr[sample(nrow(wkr),replace=TRUE),]))
Wdiag <- 1/pmax(apply(bm,1,sd,na.rm=TRUE),1e-8)^2

set.seed(20260514); ids <- sample(wkr$individual_id, min(2000, nrow(wkr)))
dat <- draws |> filter(individual_id %in% ids)
meta <- dat |> left_join(wkr |> select(individual_id, extri), by="individual_id")
ext_sigma <- function(sig){ eta<-1/0.33-sig
  list(sigma=sig, eta_w_1=eta, sigma_y_sq=s2y, T=Tend, underline_h=sc0$h_underline,
       a=w1P50^(1-sig)*hmedP50^(-(sig+eta)), gh_z=gh$nodes, gh_w=gh$weights) }

# soft choice-consistent weights: P(observed state)^lambda, self-normalized within worker
cc_weights <- function(o, meta, lambda){
  ms <- as.character(meta$model_state)
  p_obs <- ifelse(ms=="W",o$P_W, ifelse(ms=="WW",o$P_WW, ifelse(ms=="WSE",o$P_WSE,o$P_SE)))
  num <- p_obs^lambda
  den <- ave(num, meta$individual_id, FUN=function(z) sum(z, na.rm=TRUE))
  ifelse(is.finite(den)&den>0, num/den, 1/length(unique(meta$draw_id)))
}
# 11 model moments under soft-cc weights wt (lambda); shares AND conditional use wt
model_moments_cc <- function(o, meta, wt){
  w<-meta$extri; ms<-as.character(meta$model_state)
  Wtot<-sum(tapply(w, meta$individual_id, function(z) z[1]))
  shc<-function(P) sum(w*wt*P)/Wtot                         # posterior-weighted share
  m1<-shc(o$P_SE); m2<-shc(o$P_WW)+shc(o$P_WSE); m3<-shc(o$P_WSE)/m2
  cwm<-function(x,mask){ ww<-(w*wt)[mask]; xx<-x[mask]; ok<-is.finite(xx)&is.finite(ww)&ww>0
    if(!sum(ok))return(NA_real_); sum(xx[ok]*ww[ok])/sum(ww[ok]) }
  cwv<-function(x,mask){ ww<-(w*wt)[mask]; xx<-x[mask]; ok<-is.finite(xx)&is.finite(ww)&ww>0
    if(!sum(ok))return(NA_real_); m<-sum(xx[ok]*ww[ok])/sum(ww[ok]); sum(ww[ok]*(xx[ok]-m)^2)/sum(ww[ok]) }
  cww<-ms=="WW"&!is.na(meta$constrained)&meta$constrained==1; se<-ms=="SE"
  m4<-cwv(log(o$h_w2_in_WW),cww); m5<-cwv(log(o$h_se_in_SE),se)
  mic<-se&o$regime_model_SE=="micro"; ree<-se&o$regime_model_SE=="reel"
  m6<-cwm(log(o$h_se_in_SE),mic); m7<-cwm(log(o$h_se_in_SE),ree)
  msec<-function(k){ sk<-se&!is.na(meta$abatement_class)&meta$abatement_class==k
    den<-sum((w*wt)[sk],na.rm=TRUE); if(!is.finite(den)||den==0) return(NA_real_)
    sum((w*wt)[sk&o$regime_model_SE=="micro"],na.rm=TRUE)/den }
  m11<-sum(w*o$P_SE*meta$log_aSE,na.rm=TRUE)/sum(w*o$P_SE,na.rm=TRUE)
  c(m1,m2,m3,m4,m5,m6,m7,msec(1),msec(2),msec(3),m11) }

pnames<-c("gamma","gamma_MH","phi","eta_w_2","eta_se","S_L","S_H","tau")
lo<-c(0.2,0.0,0.1,0.05,0.5,0,50,0.0); hi<-c(2.0,12.0,1.0,5.0,3.5,200,600,1.0)
obj<-function(v,ext,lambda){ if(any(v<lo)||any(v>hi)) return(1e12)
  th<-as.list(setNames(v,pnames)); th$delta_SE<-0
  o<-tryCatch(solve_inner_par(th,dat,ext)$out, error=function(e) NULL); if(is.null(o)) return(1e12)
  wt<-cc_weights(o,meta,lambda); mm<-model_moments_cc(o,meta,wt); g<-mm-m_data; g[!is.finite(g)]<-0
  sum(Wdiag*g^2) }
fit<-function(sig,lambda,K=3,maxit=60){ ext<-ext_sigma(sig)
  sob<-randtoolbox::sobol(K,dim=8,scrambling=1,seed=20260514); best<-NULL
  for(k in seq_len(K)){ v0<-lo+sob[k,]*(hi-lo)
    r<-tryCatch(optim(v0,obj,ext=ext,lambda=lambda,method="Nelder-Mead",control=list(maxit=maxit,reltol=1e-3)),error=function(e) NULL)
    if(!is.null(r)&&(is.null(best)||r$value<best$value)) best<-r }
  th<-as.list(setNames(best$par,pnames)); th$delta_SE<-0; o<-solve_inner_par(th,dat,ext)$out
  wt<-cc_weights(o,meta,lambda); mm<-model_moments_cc(o,meta,wt)
  ms<-as.character(meta$model_state)
  # posterior-weighted sorting diagnostic (per-worker weighted P_SE, mean by observed state)
  pse_w <- tapply(wt*o$P_SE, meta$individual_id, sum); st <- wkr$model_state[match(names(pse_w), wkr$individual_id)]
  list(sigma=sig, lambda=lambda, Xi=ext$a*Tend^(1+ext$eta_w_1), obj=best$value, theta=best$par,
       mm=mm, W=1-mm[1]-mm[2], dual=mm[2], SE=mm[1], WSEofdual=mm[3],
       pse_obsW=mean(pse_w[st=="W"],na.rm=TRUE), pse_obsSE=mean(pse_w[st=="SE"],na.rm=TRUE),
       pse_obsWW=mean(pse_w[st=="WW"],na.rm=TRUE), pse_obsWSE=mean(pse_w[st=="WSE"],na.rm=TRUE)) }

CONFIGS <- list(c(0.9,0.0), c(0.9,0.5), c(0.9,1.0), c(0.8,1.0), c(0.95,1.0))
cat(sprintf("data: SE=%.3f dual=%.3f W=%.3f m11=%.3f\n", m_data[1],m_data[2],1-m_data[1]-m_data[2],m_data[11]))
cat(sprintf("%4s %5s %8s | %6s %6s %6s | %6s %6s %6s | %6s %6s\n",
            "sig","lam","obj","W","dual","SE","gamma","g_MH","phi","PSE|W","PSE|SE"))
RES<-list()
for(cf in CONFIGS){ r<-fit(cf[1],cf[2]); RES[[paste(cf,collapse="_")]]<-r
  cat(sprintf("%4.2f %5.2f %8.3g | %6.3f %6.3f %6.3f | %6.2f %6.2f %6.2f | %6.3f %6.3f\n",
      r$sigma,r$lambda,r$obj,r$W,r$dual,r$SE,r$theta[1],r$theta[2],r$theta[3],r$pse_obsW,r$pse_obsSE)) }
saveRDS(RES, file.path(data_dir,"cc_results.rds"))

# ---- detailed moment table (markdown) -------------------------------------
L<-c("# Choice-consistent imputation — detailed results\n",
     sprintf("Data shares: W=%.3f, dual=%.3f, SE=%.3f. Solver sample: %d workers.\n",1-m_data[1]-m_data[2],m_data[2],m_data[1],length(ids)),
     "\n## Headline (per config)\n",
     "| sigma | lambda | Xi | obj | W | dual | SE | WSE/dual | gamma | gamma_MH | phi | P(SE\\|obsW) | P(SE\\|obsSE) |",
     "|---|---|---|---|---|---|---|---|---|---|---|---|---|")
for(k in names(RES)){ r<-RES[[k]]
  L<-c(L,sprintf("| %.2f | %.2f | %.1f | %.3g | %.3f | %.3f | %.3f | %.3f | %.2f | %.2f | %.2f | %.3f | %.3f |",
    r$sigma,r$lambda,r$Xi,r$obj,r$W,r$dual,r$SE,r$WSEofdual,r$theta[1],r$theta[2],r$theta[3],r$pse_obsW,r$pse_obsSE)) }
L<-c(L,"\n## Moment-by-moment fit (data vs model)\n",
     paste0("| moment | data | ", paste(sprintf("s%.2f l%.2f",sapply(RES,`[[`,"sigma"),sapply(RES,`[[`,"lambda")),collapse=" | "), " |"),
     paste0("|---|---|",paste(rep("---",length(RES)),collapse="|"),"|"))
for(i in 1:11){ row<-sprintf("| %s | %.3f ", MNAMES[i], m_data[i])
  for(k in names(RES)) row<-paste0(row,sprintf("| %.3f ", RES[[k]]$mm[i])); L<-c(L,paste0(row,"|")) }
writeLines(L, file.path(out_dir,"choice_consistent_results.md"))

# ---- PLOTS ----------------------------------------------------------------
# (1) sigma profile (no-cc) from the earlier sweep
sw <- tryCatch(read_json(file.path(data_dir,"sigma_sweep.json")), error=function(e) NULL)
if(!is.null(sw)){
  sp<-do.call(rbind,lapply(sw,function(z) data.frame(sigma=z$sigma, obj=z$obj,
    W=z$W_share, dual=z$dual_share, SE=z$SE_share)))
  spl<-pivot_longer(sp,c(W,dual,SE),names_to="state",values_to="share")
  g1<-ggplot(spl,aes(sigma,share,colour=state))+geom_line(linewidth=1)+geom_point()+
    geom_hline(data=data.frame(state=c("W","dual","SE"),y=c(1-m_data[1]-m_data[2],m_data[2],m_data[1])),
               aes(yintercept=y,colour=state),linetype="dashed")+
    scale_colour_manual(values=c(W="#4682B4",dual="#FF8C00",SE="#DC143C"))+
    scale_y_continuous(labels=percent_format(1))+
    labs(title="(1) sigma sweep (no imputation): shares vs sigma",
         subtitle="solid = model; dashed = data target. Objective-optimal at sigma~0.9.",x="sigma",y="share")+
    annotate("text",x=Inf,y=Inf,hjust=1.05,vjust=1.5,label="dashed = data",size=3)
  ggsave(file.path(out_dir,"cc_fig1_sigma_profile.png"),g1,width=8,height=4.6,dpi=140)
}
# (2) evolution of shares: no-cc vs cc at sigma=0.9, vs data
ev<-rbind(
  data.frame(stage="data", W=1-m_data[1]-m_data[2], dual=m_data[2], SE=m_data[1]),
  data.frame(stage="no imp (lam0)", W=RES[["0.9_0"]]$W, dual=RES[["0.9_0"]]$dual, SE=RES[["0.9_0"]]$SE),
  data.frame(stage="soft cc (lam0.5)", W=RES[["0.9_0.5"]]$W, dual=RES[["0.9_0.5"]]$dual, SE=RES[["0.9_0.5"]]$SE),
  data.frame(stage="full cc (lam1)", W=RES[["0.9_1"]]$W, dual=RES[["0.9_1"]]$dual, SE=RES[["0.9_1"]]$SE))
ev$stage<-factor(ev$stage,levels=ev$stage)
evl<-pivot_longer(ev,c(W,dual,SE),names_to="state",values_to="share") |>
  mutate(state=factor(state,levels=c("W","dual","SE")))
g2<-ggplot(evl,aes(stage,share,fill=state))+geom_col(position="dodge")+
  scale_fill_manual(values=c(W="#4682B4",dual="#FF8C00",SE="#DC143C"))+
  scale_y_continuous(labels=percent_format(1))+
  labs(title="(2) shares: imputation strength lambda (sigma=0.9)",x=NULL,y="share",fill="state")+
  theme(axis.text.x=element_text(angle=12,hjust=1))
ggsave(file.path(out_dir,"cc_fig2_shares_evolution.png"),g2,width=8,height=4.6,dpi=140)
# (3) sorting evolution: P(SE) by observed state, across lambda
so<-rbind(
  data.frame(stage="no imp (lam0)", obsW=RES[["0.9_0"]]$pse_obsW, obsSE=RES[["0.9_0"]]$pse_obsSE),
  data.frame(stage="soft cc (lam0.5)", obsW=RES[["0.9_0.5"]]$pse_obsW, obsSE=RES[["0.9_0.5"]]$pse_obsSE),
  data.frame(stage="full cc (lam1)", obsW=RES[["0.9_1"]]$pse_obsW, obsSE=RES[["0.9_1"]]$pse_obsSE))
so$stage<-factor(so$stage,levels=so$stage)
sol<-pivot_longer(so,c(obsW,obsSE),names_to="observed",values_to="PSE") |>
  mutate(observed=recode(observed,obsW="observed W",obsSE="observed SE"))
g3<-ggplot(sol,aes(stage,PSE,fill=observed))+geom_col(position="dodge")+
  scale_fill_manual(values=c("observed W"="#4682B4","observed SE"="#DC143C"))+
  scale_y_continuous(labels=percent_format(1))+
  labs(title="(3) sorting: model P(SE) by OBSERVED state",
       subtitle="goal: observed-SE bar (red) should rise above observed-W (blue) as lambda increases",x=NULL,y="mean P(SE)",fill=NULL)+
  theme(axis.text.x=element_text(angle=12,hjust=1))
ggsave(file.path(out_dir,"cc_fig3_sorting_evolution.png"),g3,width=8,height=4.6,dpi=140)

cat("\n[step11] done. Tables -> Output/choice_consistent_results.md ; plots -> Output/cc_fig1-3.png\n")
