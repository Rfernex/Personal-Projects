# ======= Counterfactual split by regime and state ==================================
# Re-runs the baseline, Arm A (ceiling) and Arm B (tau subsidy, Delta_tau = 0.01179)
# and splits the change in entrepreneurship into four cells:
#   SE-micro (micro only), SE-reel (independent only),
#   WSE-micro (wage + micro), WSE-reel (wage + independent).
# This shows that most of the micro gain is reel workers switching to micro.
# Output: Data/counterfactual_regime.json, counterfactual_regime_report.md
# ==============================================================================
# Project paths (set THESIS_CODE_ROOT or edit Code/paths.R)
if (!exists("CODE_ROOT")) source(file.path(Sys.getenv("THESIS_CODE_ROOT", "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis (Code)/Code"), "paths.R"))
SD<-STRUCT_DIR
suppressMessages(source(file.path(SD,"est_common.R"))); source(file.path(SD,"cost_dispersion.R")); source(file.path(SD,"chunked_solver.R"))
suppressMessages({library(jsonlite);library(dplyr)})
options(solver_ncores=4); NBATCH<-10; T0<-Sys.time()
RPT<-c(); say<-function(...){l<-sprintf(...);cat(l,"\n");flush.console();RPT<<-c(RPT,l)}
el<-function()as.numeric(Sys.time()-T0,units="mins")

PN<-c("gamma_se","gamma_MH","phi","eta_w2","eta_se","S_L","S_H","tau","lambda_L","delta_sel")
p<-sapply(PN,function(n)as.numeric(read_json(file.path(SD,"Data/theta_hat_full.json"))$theta_hat[[n]]))
ca<-read_json(file.path(SD,"Data/calib_scalars_4state.json"))$calib; tIR<-as.numeric(ca$t_IR); kap<-as.numeric(ca$kappa_reel)
ext<-ext_sigma(0.90); s2y<-ext$sigma_y_sq; dSE0<-p["delta_sel"]
ap<-read_json(file.path(SD,"Data/ability_params_v3.json")); vo<-as.numeric(ap$scalars$varrho)
gm<-function(l,k)setNames(sapply(l,function(e){v<-e[[k]];if(is.null(v))NA else v}),sapply(l,function(e)e$cell))
muW<-gm(ap$wage_primary,"mu");sigW<-sqrt(gm(ap$wage_primary,"sigma_sq"));muSE<-gm(ap$entrepreneurial,"mu");sigSE<-sqrt(gm(ap$entrepreneurial,"sigma_SE_sq"))
DTAU<-0.01179   # matched premium found by counterfactual.R
say("=== regime-split counterfactual === theta_hat_full ; matched dtau=%.5f ; start %s",DTAU,format(T0))

# Same frozen frame as the counterfactual
d<-draws|>arrange(individual_id,draw_id); dr<-d$model_state%in%c("W","WW")
mSi<-muSE[d$cell];sSi<-sigSE[d$cell];mWi<-muW[d$cell];sWi<-sigW[d$cell]
zr<-(d$log_aSE-mSi-vo*(sSi/sWi)*(d$log_aW-mWi))/(sSi*sqrt(1-vo^2))
d$log_aSE[dr]<-(mSi+0.23*(sSi/sWi)*(d$log_aW-mWi)+sSi*sqrt(1-0.23^2)*zr)[dr]
d<-apply_cost_dispersion(d,kap,tIR,sigma_cost=0.07)
ex<-(d|>left_join(wkr|>select(individual_id,extri),by="individual_id"))$extri; W<-sum(ex)
PRE<-precompute_inner(d,ext); acl<-d$abatement_class
ratio<-ifelse(acl%in%c(1,2),170000/82800,ifelse(acl==3,70000/33200,170000/82800))
say("frame built (%d rows) at %.2f min",nrow(d),el())

# Solve at tau + dtau, before or after the ceiling change
solve_o<-function(dtau,flip){ thl<-list(gamma=p[1],gamma_MH=p[2],phi=p[3],eta_w_2=p[4],eta_se=p[5],S_L=p[6],S_H=p[7],tau=p[8]+dtau,delta_SE=dSE0)
  PU<-PRE; if(flip) PU$barM<-PRE$barM*ratio
  o<-rescaleP(solve_inner_chunked(thl,d,ext,pre=PU,nbatch=NBATCH)$out, p["lambda_L"]); say("  solved (dtau=%.5f flip=%d) at %.2f min",dtau,flip,el()); o }

# Weighted shares of the four regime x state cells
cells<-function(o){ micS<-o$regime_model_SE=="micro"; micW<-o$regime_model_WSE=="micro"
  c(SEm=sum(ex*o$P_SE*micS,na.rm=T)/W, SEr=sum(ex*o$P_SE*(!micS),na.rm=T)/W,
    WSEm=sum(ex*o$P_WSE*micW,na.rm=T)/W, WSEr=sum(ex*o$P_WSE*(!micW),na.rm=T)/W) }
pool<-function(o) sum(ex*(o$P_SE+o$P_WSE),na.rm=T)/W

a0<-solve_o(0,FALSE); aM<-solve_o(0,TRUE); aT<-solve_o(DTAU,FALSE)
s0<-cells(a0); sM<-cells(aM); sT<-cells(aT)
# Print baseline, change under Arm A, change under Arm B
LBL<-c(SEm="micro only (SE-micro)", SEr="independent only (SE-reel)", WSEm="wage + micro (WSE-micro)", WSEr="wage + independent (WSE-reel)")

say("\nmatch check: pool (SE+WSE) share  baseline=%.5f  M-arm=%.5f (dE=%+.5f)  tau-arm=%.5f (dE=%+.5f)",
    pool(a0),pool(aM),pool(aM)-pool(a0),pool(aT),pool(aT)-pool(a0))
say("\n=== shares by regime x type (extri-weighted, of all workers) ===")
say("%-32s %10s %10s %10s | %12s %12s","category","baseline","M-reform","tau-subs","dM","dtau")
for(k in names(LBL)) say("%-32s %10.5f %10.5f %10.5f | %+12.5f %+12.5f",LBL[k],s0[k],sM[k],sT[k],sM[k]-s0[k],sT[k]-s0[k])
say("%-32s %10.5f %10.5f %10.5f | %+12.5f %+12.5f","TOTAL SE (micro+reel)",s0["SEm"]+s0["SEr"],sM["SEm"]+sM["SEr"],sT["SEm"]+sT["SEr"],(sM["SEm"]+sM["SEr"])-(s0["SEm"]+s0["SEr"]),(sT["SEm"]+sT["SEr"])-(s0["SEm"]+s0["SEr"]))
say("%-32s %10.5f %10.5f %10.5f | %+12.5f %+12.5f","TOTAL WSE (micro+reel)",s0["WSEm"]+s0["WSEr"],sM["WSEm"]+sM["WSEr"],sT["WSEm"]+sT["WSEr"],(sM["WSEm"]+sM["WSEr"])-(s0["WSEm"]+s0["WSEr"]),(sT["WSEm"]+sT["WSEr"])-(s0["WSEm"]+s0["WSEr"]))
say("%-32s %10.5f %10.5f %10.5f | %+12.5f %+12.5f","TOTAL micro (SE+WSE)",s0["SEm"]+s0["WSEm"],sM["SEm"]+sM["WSEm"],sT["SEm"]+sT["WSEm"],(sM["SEm"]+sM["WSEm"])-(s0["SEm"]+s0["WSEm"]),(sT["SEm"]+sT["WSEm"])-(s0["SEm"]+s0["WSEm"]))
say("%-32s %10.5f %10.5f %10.5f | %+12.5f %+12.5f","TOTAL reel/indep (SE+WSE)",s0["SEr"]+s0["WSEr"],sM["SEr"]+sM["WSEr"],sT["SEr"]+sT["WSEr"],(sM["SEr"]+sM["WSEr"])-(s0["SEr"]+s0["WSEr"]),(sT["SEr"]+sT["WSEr"])-(s0["SEr"]+s0["WSEr"]))

# Save
write_json(list(baseline=as.list(s0),M=as.list(sM),tau=as.list(sT),dtau=DTAU,
  dE_M=pool(aM)-pool(a0),dE_tau=pool(aT)-pool(a0)),file.path(SD,"Data/counterfactual_regime.json"),auto_unbox=T,digits=6,pretty=T)
writeLines(gsub(";",",",gsub("—","-",RPT)),file.path(SD,"counterfactual_regime_report.md"))
say("\n=== DONE (%.1f min) -> counterfactual_regime_report.md ===",el())
