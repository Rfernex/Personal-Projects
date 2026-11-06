# ==== Shared estimation core for the lever sequence (sourced by step12_lever*.R) =
# Loads data, defines the 11 data/model moments (soft choice-consistent), the
# diagonal weight, the solver sample, and helpers. Levers toggle on top of this.
# =============================================================================
if (!require("pacman")) install.packages("pacman")
pacman::p_load(arrow, dplyr, jsonlite, statmod, randtoolbox)
.SD_ <- "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Structural_Estimation_tIR010"
data_dir <- file.path(.SD_,"Data"); out_dir <- file.path(.SD_,"Output")
source(file.path(.SD_,"step6_inner_solver.R"))
options(solver_ncores = max(1, parallel::detectCores()-2))

panel <- read_parquet(file.path(data_dir,"panel_step2_v6.parquet"))
draws <- read_parquet(file.path(data_dir,"draws_4state_v2.parquet"))
calib <- read_json(file.path(data_dir,"calib_scalars_4state.json"))$calib
s2y   <- as.numeric(read_json(file.path(data_dir,"ability_params.json"))$scalars$sigma_y_sq)
sc0   <- readRDS(file.path(data_dir,"step0_scalars_4state.rds")); gh <- statmod::gauss.quad(9,"hermite")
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
MNAMES <- c("Solo SE share","Dual share (WW+WSE)","Hybrid (WSE) share of dual",
            "Var log 2nd-job hours (WW)","Var log SE hours",
            "Mean log SE hours (micro)","Mean log SE hours (reel)",
            "Micro share: goods sales","Micro share: services","Micro share: liberal/BNC",
            "Mean log SE earnings")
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
set.seed(20260514); B<-150
bm <- replicate(B, data_moments(wkr[sample(nrow(wkr),replace=TRUE),]))
Wdiag <- 1/pmax(apply(bm,1,sd,na.rm=TRUE),1e-8)^2

set.seed(20260514); ids <- sample(wkr$individual_id, min(2000, nrow(wkr)))
dat <- draws |> filter(individual_id %in% ids)
meta <- dat |> left_join(wkr |> select(individual_id, extri), by="individual_id")
ext_sigma <- function(sig){ eta<-1/0.33-sig
  list(sigma=sig, eta_w_1=eta, sigma_y_sq=s2y, T=Tend, underline_h=sc0$h_underline,
       a=w1P50^(1-sig)*hmedP50^(-(sig+eta)), gh_z=gh$nodes, gh_w=gh$weights) }

# Re-scale the discrete-choice probabilities by a logit scale lambda_L (Lever 1).
# lambda_L=1 -> solver's own probabilities. Recomputes P from the V columns; the
# additive U value u_bar (Lever 4) is appended as a 5th column when supplied.
rescaleP <- function(o, lamL=1, uU=NULL){
  Vm <- cbind(o$V_W,o$V_WW,o$V_WSE,o$V_SE); if(!is.null(uU)) Vm <- cbind(Vm, uU)
  Vm <- Vm/lamL; Vm[!is.finite(Vm) & Vm!=-Inf] <- -1e9
  vmax <- apply(Vm,1,max); P <- exp(Vm-vmax); P <- P/rowSums(P)
  o$P_W<-P[,1]; o$P_WW<-P[,2]; o$P_WSE<-P[,3]; o$P_SE<-P[,4]
  if(!is.null(uU)) o$P_U <- P[,5]; o }

cc_weights <- function(o, meta, lambda){
  ms<-as.character(meta$model_state)
  p_obs<-ifelse(ms=="W",o$P_W, ifelse(ms=="WW",o$P_WW, ifelse(ms=="WSE",o$P_WSE,o$P_SE)))
  num<-p_obs^lambda; den<-ave(num, meta$individual_id, FUN=function(z) sum(z,na.rm=TRUE))
  ifelse(is.finite(den)&den>0, num/den, 1/length(unique(meta$draw_id))) }

# 11 model moments (soft cc). me_pri, me_sec add measurement-error variance to the
# var.logh moments (Lever 2, default 0).
model_moments_cc <- function(o, meta, wt, me_pri=0, me_sec=0, delta_sel=0){
  w<-meta$extri; ms<-as.character(meta$model_state)
  Wtot<-sum(tapply(w, meta$individual_id, function(z) z[1]))
  shc<-function(P) sum(w*wt*P)/Wtot
  m1<-shc(o$P_SE); m2<-shc(o$P_WW)+shc(o$P_WSE); m3<-shc(o$P_WSE)/m2
  cwm<-function(x,mask){ ww<-(w*wt)[mask]; xx<-x[mask]; ok<-is.finite(xx)&is.finite(ww)&ww>0; if(!sum(ok))return(NA_real_); sum(xx[ok]*ww[ok])/sum(ww[ok]) }
  cwv<-function(x,mask){ ww<-(w*wt)[mask]; xx<-x[mask]; ok<-is.finite(xx)&is.finite(ww)&ww>0; if(!sum(ok))return(NA_real_); m<-sum(xx[ok]*ww[ok])/sum(ww[ok]); sum(ww[ok]*(xx[ok]-m)^2)/sum(ww[ok]) }
  cww<-ms=="WW"&!is.na(meta$constrained)&meta$constrained==1; se<-ms=="SE"
  m4<-cwv(log(o$h_w2_in_WW),cww)+me_sec; m5<-cwv(log(o$h_se_in_SE),se)+me_pri
  mic<-se&o$regime_model_SE=="micro"; ree<-se&o$regime_model_SE=="reel"
  m6<-cwm(log(o$h_se_in_SE),mic); m7<-cwm(log(o$h_se_in_SE),ree)
  msec<-function(k){ sk<-se&!is.na(meta$abatement_class)&meta$abatement_class==k
    den<-sum((w*wt)[sk],na.rm=TRUE); if(!is.finite(den)||den==0) return(NA_real_)
    sum((w*wt)[sk&o$regime_model_SE=="micro"],na.rm=TRUE)/den }
  m11<-sum(w*o$P_SE*(meta$log_aSE+delta_sel),na.rm=TRUE)/sum(w*o$P_SE,na.rm=TRUE)
  c(m1,m2,m3,m4,m5,m6,m7,msec(1),msec(2),msec(3),m11) }

# generic multistart Nelder-Mead fit; `starts` = explicit warm-start vectors
# (each clamped to [lo,hi]) run IN ADDITION to the K Sobol starts.
fit_ms <- function(objf, lo, hi, K=4, maxit=70, starts=list()){
  sob<-randtoolbox::sobol(K,dim=length(lo),scrambling=1,seed=20260514)
  warm<-lapply(starts, function(v) pmin(pmax(v,lo),hi))
  v_list<-c(warm, lapply(seq_len(K), function(k) lo+sob[k,]*(hi-lo)))
  best<-NULL
  for(v0 in v_list){ r<-tryCatch(optim(v0,objf,method="Nelder-Mead",control=list(maxit=maxit,reltol=1e-3)),error=function(e) NULL)
    if(!is.null(r)&&(is.null(best)||r$value<best$value)) best<-r }
  best }

# append a stage record to the evolution results file
RESF <- file.path(data_dir,"evolution_results.rds")
append_stage <- function(rec){
  ev <- if(file.exists(RESF)) readRDS(RESF) else list(m_data=m_data, MNAMES=MNAMES, stages=list())
  ev$stages[[as.character(rec$stage)]] <- rec; saveRDS(ev, RESF); ev }

sorting_diag <- function(o, wt, meta){
  pse<-tapply(wt*o$P_SE, meta$individual_id, sum)
  st<-wkr$model_state[match(names(pse), wkr$individual_id)]
  c(W=mean(pse[st=="W"],na.rm=TRUE), SE=mean(pse[st=="SE"],na.rm=TRUE)) }

cat(sprintf("[est_common] loaded. data SE=%.3f dual=%.3f W=%.3f m11=%.3f ; %d workers in solver sample\n",
            m_data[1],m_data[2],1-m_data[1]-m_data[2],m_data[11], length(ids)))
