# =============================================================================
# sigma_cost_sweep.R -- the missing Part 6 robustness: CPIE ratio at
# sigma_cost in {0.05, 0.07, 0.09}. 0.07 baseline ratio=7.387 (from the main run).
# Reuses the counterfactual's frame + arms + ratio logic. Appends to the report.
# =============================================================================
SD<-"/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Structural_Estimation_tIR010"
suppressMessages(source(file.path(SD,"est_common.R"))); source(file.path(SD,"cost_dispersion.R")); source(file.path(SD,"chunked_solver.R"))
suppressMessages({library(jsonlite);library(dplyr)})
options(solver_ncores=4); NBATCH<-10; Rd<-25; T0<-Sys.time()
RPT<-c(); say<-function(...){l<-sprintf(...);cat(l,"\n");flush.console();RPT<<-c(RPT,l)}; el<-function()as.numeric(Sys.time()-T0,units="hours")
hb<-function(tag)write_json(list(tag=tag,elapsed_h=el()),file.path(SD,"Data/sc_heartbeat.json"),auto_unbox=T)
PN<-c("gamma_se","gamma_MH","phi","eta_w2","eta_se","S_L","S_H","tau","lambda_L","delta_sel")
j<-read_json(file.path(SD,"Data/theta_hat_full.json")); p<-sapply(PN,function(n)as.numeric(j$theta_hat[[n]]))
ca<-read_json(file.path(SD,"Data/calib_scalars_4state.json"));cb<-ca$calib;tIR<-as.numeric(cb$t_IR);kap<-as.numeric(cb$kappa_reel);denom<-(1-kap)*(1-tIR)
ext<-ext_sigma(0.90);s2y<-ext$sigma_y_sq;dSE<-p["delta_sel"];ap<-read_json(file.path(SD,"Data/ability_params_v3.json"));vo<-as.numeric(ap$scalars$varrho)
gm<-function(l,k)setNames(sapply(l,function(e){v<-e[[k]];if(is.null(v))NA else v}),sapply(l,function(e)e$cell))
muW<-gm(ap$wage_primary,"mu");sigW<-sqrt(gm(ap$wage_primary,"sigma_sq"));muSE<-gm(ap$entrepreneurial,"mu");sigSE<-sqrt(gm(ap$entrepreneurial,"sigma_SE_sq"))
make_frame<-function(sigcost){ d<-draws|>arrange(individual_id,draw_id); dr<-d$model_state%in%c("W","WW");mSi<-muSE[d$cell];sSi<-sigSE[d$cell];mWi<-muW[d$cell];sWi<-sigW[d$cell]
  zr<-(d$log_aSE-mSi-vo*(sSi/sWi)*(d$log_aW-mWi))/(sSi*sqrt(1-vo^2)); d$log_aSE[dr]<-(mSi+0.23*(sSi/sWi)*(d$log_aW-mWi)+sSi*sqrt(1-0.23^2)*zr)[dr]
  d<-apply_cost_dispersion(d,kap,tIR,sigma_cost=sigcost); ex<-(d|>left_join(wkr|>select(individual_id,extri),by="individual_id"))$extri
  muYe<-exp(d$log_aSE+0.5*s2y+dSE); cSE<-pmin(pmax(1-d$rho_r_SE_i/denom,1e-4),1-1e-4); cW<-pmin(pmax(1-d$rho_r_WSE_i/denom,1e-4),1-1e-4)
  rsE_m<-pmax(1-cSE-d$rho_m_SE_i,0); rsE_r<-pmax((1-cSE)-d$rho_r_SE_i,0); rW_m<-pmax(1-cW-d$rho_m_WSE_i,0); rW_r<-pmax((1-cW)-d$rho_r_WSE_i,0)
  PRE<-precompute_inner(d,ext); acl<-d$abatement_class; ratio<-ifelse(acl%in%c(1,2),170000/82800,ifelse(acl==3,70000/33200,170000/82800))
  list(d=d,ex=ex,muYe=muYe,rsE_m=rsE_m,rsE_r=rsE_r,rW_m=rW_m,rW_r=rW_r,PRE=PRE,ratio=ratio,acl=acl,w1=PRE$w1,w2=PRE$w2,muY=exp(d$log_aSE+0.5*s2y),pop=sum(ex)/Rd) }
solve_o<-function(SL,SH,tauv,flip,fr){ thl<-list(gamma=p[1],gamma_MH=p[2],phi=p[3],eta_w_2=p[4],eta_se=p[5],S_L=SL,S_H=SH,tau=tauv,delta_SE=p[10])
  PU<-fr$PRE; if(flip) PU$barM<-fr$PRE$barM*fr$ratio; o<-rescaleP(solve_inner_chunked(thl,fr$d,ext,pre=PU,nbatch=NBATCH)$out,p[9]); hb(sprintf("sc solve tau=%.3f flip=%d at %.2fh",tauv,flip,el())); o }
tax_pieces<-function(o,fr){ Tw_W<-cb$tau_soc*fr$w1*o$h_w1_in_W + tIR*0.9*fr$w1*o$h_w1_in_W; Tw_WW<-cb$tau_soc*(fr$w1*o$h_w1_in_WW+fr$w2*o$h_w2_in_WW) + tIR*0.9*(fr$w1*o$h_w1_in_WW+fr$w2*o$h_w2_in_WW)  # FIX: flat wage IR added, symmetric with ent side
  toSE<-fr$muYe*o$h_se_in_SE; rSE<-ifelse(o$regime_model_SE=="micro",fr$rsE_m,fr$rsE_r); T_SE<-rSE*toSE
  toW<-fr$muYe*o$h_se_in_WSE; rWS<-ifelse(o$regime_model_WSE=="micro",fr$rW_m,fr$rW_r); ent_WSE<-rWS*toW
  list(exptax=o$P_W*Tw_W+o$P_WW*Tw_WW+o$P_WSE*(cb$tau_soc*fr$w1*o$h_w1_in_WSE + tIR*0.9*fr$w1*o$h_w1_in_WSE+ent_WSE)+o$P_SE*T_SE) }
rev_of<-function(tp,fr) sum(fr$ex*tp$exptax,na.rm=T)/Rd
poolsum<-function(o,fr) (sum(fr$ex*o$P_SE,na.rm=T)+sum(fr$ex*o$P_WSE,na.rm=T))/sum(fr$ex)
ratio_at<-function(fr){ a0<-solve_o(p["S_L"],p["S_H"],p["tau"],FALSE,fr);a1<-solve_o(p["S_L"],p["S_H"],p["tau"],TRUE,fr)
  dEa<-poolsum(a1,fr)-poolsum(a0,fr); r0<-rev_of(tax_pieces(a0,fr),fr);r1<-rev_of(tax_pieces(a1,fr),fr); dTa<-r0-r1; p0<-poolsum(a0,fr)
  fb<-function(dt){ob<-solve_o(p["S_L"],p["S_H"],p["tau"]+dt,FALSE,fr);poolsum(ob,fr)-p0-dEa}
  hb2<-if(fb(0)*fb(0.5)<0)0.5 else 2.0; rt<-tryCatch(uniroot(fb,c(0,hb2),tol=1e-5)$root,error=function(e)NA)
  if(is.na(rt))return(c(ratio=NA,dtau=NA,dEa=dEa))
  ob<-solve_o(p["S_L"],p["S_H"],p["tau"]+rt,FALSE,fr); dTb<-r0-rev_of(tax_pieces(ob,fr),fr)
  c(ratio=dTa/dTb, dtau=rt, dEa=dEa, dTaxA=dTa, dTaxB=dTb, CPIE_A=dTa/(dEa*fr$pop)) }
say("=== sigma_cost sweep (CPIE ratio) -- start %s, ETA ~1h ===",format(T0))
res<-list()  # recompute ALL three under the new spec (t_IR=0.10 + wage-IR fix); old hardcoded 0.07=7.387 was pre-fix
for(sc in c(0.05,0.07,0.09)){ say("building frame sigma_cost=%.2f at %.2fh ...",sc,el()); fr<-make_frame(sc); rr<-ratio_at(fr)
  res[[as.character(sc)]]<-rr; say("sigma_cost=%.2f: CPIE ratio=%.3f  Delta_tau=%.5f  Delta_E_A=%+.6f  (%.2fh)",sc,rr["ratio"],rr["dtau"],rr["dEa"],el()) }
rr_all<-sapply(c("0.05","0.07","0.09"),function(k)res[[k]]["ratio"])
say("\nCPIE ratio across sigma_cost {0.05, 0.07, 0.09} = {%.3f, %.3f, %.3f} ; range [%.3f, %.3f]",rr_all[1],rr_all[2],rr_all[3],min(rr_all),max(rr_all))
say("Delta_tau across sigma_cost = {%.5f, %.5f, %.5f}",res[["0.05"]]["dtau"],res[["0.07"]]["dtau"],res[["0.09"]]["dtau"])
write_json(list(sigma_cost=c(0.05,0.07,0.09),ratio=as.numeric(rr_all),
  dtau=c(res[["0.05"]]["dtau"],res[["0.07"]]["dtau"],res[["0.09"]]["dtau"]),range=c(min(rr_all),max(rr_all))),
  file.path(SD,"sigma_cost_sweep.json"),auto_unbox=T,pretty=T,digits=6)
cat(file=file.path(SD,"counterfactual_report.md"),append=TRUE,
  sprintf("\n## sigma_cost sweep (completed)\nCPIE ratio at sigma_cost 0.05 / 0.07 / 0.09 = %.3f / %.3f / %.3f, range [%.3f, %.3f]. Delta_tau = %.5f / %.5f / %.5f. The headline ratio is %s across the sigma_cost band, the policy-relevant uncertainty the estimation flagged.\n",
    rr_all[1],rr_all[2],rr_all[3],min(rr_all),max(rr_all),res[["0.05"]]["dtau"],res[["0.07"]]["dtau"],res[["0.09"]]["dtau"],
    ifelse(max(rr_all)-min(rr_all)<1.5,"stable","sensitive")))
writeLines(RPT,file.path(SD,"sigma_cost_sweep_report.md")); cat(sprintf("\n=== SIGMA_COST SWEEP COMPLETE (%.2fh) ===\n",el()))
