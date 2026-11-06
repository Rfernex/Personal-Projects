# =============================================================================
# step_fiscal_tir_sweep.R -- STEP 5: fiscal-side t_IR sensitivity.
# Holds the GMM estimate + solved allocations FIXED (t_IR only enters revenue
# accounting, NOT the solve). Solve Arm A (baseline M0 + reformed cap) and Arm B
# (tau-subsidy matched to Delta_E_A) ONCE, then recompute the tax pieces at each
# fiscal t_IR in {0.05,0.10,0.15,0.20}, symmetric on BOTH sides (wage + ent).
# Reports per t_IR: W->SE margin sign, total Delta_Tax sign, CPIE ratio A/B.
# Because cSE=c is t_IR-independent (rho_r/denom=1-c exactly), the collected
# micro/reel rates are exactly linear in t_IR: reconstructable post-hoc.
# =============================================================================
SD<-"/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Structural_Estimation_tIR010"
suppressMessages(source(file.path(SD,"est_common.R"))); source(file.path(SD,"cost_dispersion.R")); source(file.path(SD,"chunked_solver.R"))
suppressMessages({library(jsonlite);library(dplyr)})
options(solver_ncores=4); NBATCH<-10; T0<-Sys.time(); Rd<-25
RPT<-c(); say<-function(...){l<-sprintf(...);cat(l,"\n");flush.console();RPT<<-c(RPT,l)}; el<-function()as.numeric(Sys.time()-T0,units="hours")
hb<-function(tag)write_json(list(tag=tag,elapsed_h=el()),file.path(SD,"Data/fs_heartbeat.json"),auto_unbox=T)
PN<-c("gamma_se","gamma_MH","phi","eta_w2","eta_se","S_L","S_H","tau","lambda_L","delta_sel")

j<-read_json(file.path(SD,"Data/theta_hat_full.json")); p<-sapply(PN,function(n)as.numeric(j$theta_hat[[n]]))
ca<-read_json(file.path(SD,"Data/calib_scalars_4state.json")); cb<-ca$calib
tIR0<-as.numeric(cb$t_IR); kap<-as.numeric(cb$kappa_reel); tau_soc<-as.numeric(cb$tau_soc); denom<-(1-kap)*(1-tIR0)
say("=== STEP 5: fiscal t_IR sweep === baseline fiscal t_IR=%.3f ; theta from theta_hat_full.json (GMM at structural t_IR=0.10)",tIR0)
say("grid: fiscal t_IR in {0.05, 0.10, 0.15, 0.20} ; SOLVE held fixed (structural rho at 0.10); ONLY revenue accounting varies, symmetric both sides.")
ext<-ext_sigma(0.90); s2y<-ext$sigma_y_sq; dSE<-p["delta_sel"]
ap<-read_json(file.path(SD,"Data/ability_params_v3.json")); vo<-as.numeric(ap$scalars$varrho)
gm<-function(l,k)setNames(sapply(l,function(e){v<-e[[k]];if(is.null(v))NA else v}),sapply(l,function(e)e$cell))
muW<-gm(ap$wage_primary,"mu");sigW<-sqrt(gm(ap$wage_primary,"sigma_sq"));muSE<-gm(ap$entrepreneurial,"mu");sigSE<-sqrt(gm(ap$entrepreneurial,"sigma_SE_sq"))
a_of<-function(cl) ifelse(cl==1,0.71,ifelse(cl==2,0.50,ifelse(cl==3,0.34,0.34)))  # class4 immaterial (never micro-regime)

make_frame<-function(sigcost){
  d<-draws|>arrange(individual_id,draw_id); dr<-d$model_state%in%c("W","WW");mSi<-muSE[d$cell];sSi<-sigSE[d$cell];mWi<-muW[d$cell];sWi<-sigW[d$cell]
  zr<-(d$log_aSE-mSi-vo*(sSi/sWi)*(d$log_aW-mWi))/(sSi*sqrt(1-vo^2)); d$log_aSE[dr]<-(mSi+0.23*(sSi/sWi)*(d$log_aW-mWi)+sSi*sqrt(1-0.23^2)*zr)[dr]
  d<-apply_cost_dispersion(d,kap,tIR0,sigma_cost=sigcost)
  ex<-(d|>left_join(wkr|>select(individual_id,extri),by="individual_id"))$extri
  muYe<-exp(d$log_aSE+0.5*s2y+dSE)
  cSE<-pmin(pmax(1-d$rho_r_SE_i/denom,1e-4),1-1e-4); cW<-pmin(pmax(1-d$rho_r_WSE_i/denom,1e-4),1-1e-4)
  rsE_m<-pmax(1-cSE-d$rho_m_SE_i,0); rsE_r<-pmax((1-cSE)-d$rho_r_SE_i,0)
  rW_m<-pmax(1-cW-d$rho_m_WSE_i,0);  rW_r<-pmax((1-cW)-d$rho_r_WSE_i,0)
  PRE<-precompute_inner(d,ext); acl<-d$abatement_class; ratio<-ifelse(acl%in%c(1,2),170000/82800,ifelse(acl==3,70000/33200,170000/82800))
  # per-row increment coefficients (d rate / d tIR), for symmetric fiscal reparametrization
  a1<-1-a_of(acl)                       # micro:  d rsE_m/d tIR = (1-a)
  ccSE<-d$rho_r_SE_i/denom              # reel SE: (1-c) = rho_r/denom  -> d rsE_r/d tIR = (1-kap)(1-c)
  ccW <-d$rho_r_WSE_i/denom             # reel WSE
  list(d=d,ex=ex,muYe=muYe,rsE_m=rsE_m,rsE_r=rsE_r,rW_m=rW_m,rW_r=rW_r,PRE=PRE,ratio=ratio,acl=acl,
       w1=PRE$w1,w2=PRE$w2,muY=exp(d$log_aSE+0.5*s2y),pop=sum(ex)/Rd,
       a1=a1,ccSE=ccSE,ccW=ccW)
}
FR<-make_frame(0.07); say("frame ready at %.2fh (full sample %d rows)",el(),nrow(FR$d))

# analytic sanity: rsE_m should equal kappa_m + tIR0*(1-a) on micro rows -> increment coef (1-a) exact
kmap<-unlist(cb$kappa_micro_map); km_i<-as.numeric(kmap[as.character(FR$acl)]); rec<-km_i+tIR0*FR$a1
mrow<-is.finite(rec)&FR$acl%in%c(1,2,3)
say("sanity: max|rsE_m - (kappa_m+tIR0*(1-a))| over micro-class rows = %.3e (should be ~0 => linear-in-tIR exact)",max(abs(FR$rsE_m-rec)[mrow],na.rm=T))

solve_o<-function(SL,SH,tauv,flip,fr){ thl<-list(gamma=p[1],gamma_MH=p[2],phi=p[3],eta_w_2=p[4],eta_se=p[5],S_L=SL,S_H=SH,tau=tauv,delta_SE=p[10])
  PU<-fr$PRE; if(flip) PU$barM<-fr$PRE$barM*fr$ratio
  o<-rescaleP(solve_inner_chunked(thl,fr$d,ext,pre=PU,nbatch=NBATCH)$out, p[9]); hb(sprintf("solve S=%g/%g tau=%.3f flip=%d at %.2fh",SL,SH,tauv,flip,el())); o }

# tax pieces at an ARBITRARY fiscal t_IR (symmetric both sides), solve held fixed
tax_at<-function(o,fr,tf){ dt<-tf-tIR0
  rsE_m<-pmax(fr$rsE_m+dt*fr$a1,0); rsE_r<-pmax(fr$rsE_r+dt*(1-kap)*fr$ccSE,0)
  rW_m <-pmax(fr$rW_m +dt*fr$a1,0); rW_r <-pmax(fr$rW_r +dt*(1-kap)*fr$ccW ,0)
  Tw_W <-tau_soc*fr$w1*o$h_w1_in_W  + tf*0.9*fr$w1*o$h_w1_in_W
  Tw_WW<-tau_soc*(fr$w1*o$h_w1_in_WW+fr$w2*o$h_w2_in_WW) + tf*0.9*(fr$w1*o$h_w1_in_WW+fr$w2*o$h_w2_in_WW)
  wage_WSE<-tau_soc*fr$w1*o$h_w1_in_WSE + tf*0.9*fr$w1*o$h_w1_in_WSE
  toSE<-fr$muYe*o$h_se_in_SE; rSE<-ifelse(o$regime_model_SE=="micro",rsE_m,rsE_r); T_SE<-rSE*toSE
  toW<-fr$muYe*o$h_se_in_WSE; rWS<-ifelse(o$regime_model_WSE=="micro",rW_m,rW_r); ent_WSE<-rWS*toW
  wage_part<-o$P_W*Tw_W+o$P_WW*Tw_WW+o$P_WSE*wage_WSE; ent_part<-o$P_WSE*ent_WSE+o$P_SE*T_SE
  list(exptax=wage_part+ent_part,wage=wage_part,ent=ent_part,T_SE=T_SE,ent_WSE=ent_WSE) }
rev_of<-function(tp,fr) sum(fr$ex*tp$exptax,na.rm=T)/Rd
poolsum<-function(o,fr) (sum(fr$ex*o$P_SE,na.rm=T)+sum(fr$ex*o$P_WSE,na.rm=T))/sum(fr$ex)

# ---- solve the three allocations ONCE (fiscal t_IR does not enter the solve) ----
say("\n--- solving Arm A (baseline cap + reformed cap) and Arm B (tau-subsidy) once, %.2fh ---",el())
oA0<-solve_o(p["S_L"],p["S_H"],p["tau"],FALSE,FR)
oA1<-solve_o(p["S_L"],p["S_H"],p["tau"],TRUE ,FR)
pool0<-poolsum(oA0,FR); pool1<-poolsum(oA1,FR); dE_A<-pool1-pool0; N_A<-dE_A*FR$pop
say("Arm A: Delta_E_A=%+.5f N_A=%.0f",dE_A,N_A)
fB<-function(dtau){ ob<-solve_o(p["S_L"],p["S_H"],p["tau"]+dtau,FALSE,FR); poolsum(ob,FR)-pool0-dE_A }
flo<-fB(0); fhi<-fB(0.5); hi_b<-if(flo*fhi>0){ f2<-fB(2.0); if(flo*f2>0) stop("cannot bracket"); 2.0 } else 0.5
dtauB<-uniroot(fB,c(0,hi_b),tol=1e-5)$root; oB<-solve_o(p["S_L"],p["S_H"],p["tau"]+dtauB,FALSE,FR)
poolB<-poolsum(oB,FR); dE_B<-poolB-pool0; N_B<-dE_B*FR$pop
say("Arm B: Delta_tau=%.5f Delta_E_B=%+.5f (match err %.2e) N_B=%.0f",dtauB,dE_B,abs(dE_B-dE_A),N_B)

# ---- sweep fiscal t_IR ----
say("\n=== FISCAL t_IR SWEEP (solve fixed; revenue recomputed) ===")
say("%-8s | %12s %12s | %12s %10s | %10s","t_IR","dTax_A","dTax_B","W->SE(chB)","tot sign","CPIE A/B")
GRID<-c(0.05,0.10,0.15,0.20); rows<-list()
for(tf in GRID){
  R0<-rev_of(tax_at(oA0,FR,tf),FR); R1<-rev_of(tax_at(oA1,FR,tf),FR); RB<-rev_of(tax_at(oB,FR,tf),FR)
  tpA0<-tax_at(oA0,FR,tf); tpA1<-tax_at(oA1,FR,tf)
  dTax_A<-R0-R1; dTax_B<-R0-RB; CPIE_A<-dTax_A/N_A; CPIE_B<-dTax_B/N_B; ratio<-CPIE_A/CPIE_B
  # channels at this tf: A=wage revenue change, C=micro scale-up, B=switch residual
  Rg0<-sum(FR$ex*tpA0$wage)/Rd; Rg1<-sum(FR$ex*tpA1$wage)/Rd; Re0<-sum(FR$ex*tpA0$ent)/Rd; Re1<-sum(FR$ex*tpA1$ent)/Rd
  chA<-Rg0-Rg1
  chC<-sum(FR$ex*( oA1$P_SE*(oA1$regime_model_SE=="micro")*(tpA0$T_SE-tpA1$T_SE) + oA1$P_WSE*(oA1$regime_model_WSE=="micro")*(tpA0$ent_WSE-tpA1$ent_WSE) ),na.rm=T)/Rd
  chB<-(Re0-Re1)-chC
  # W->SE margin: net fiscal effect on wage->SE switchers = ent gained - wage lost = -(chA) captured via total minus scale-up
  wse_sign<-ifelse(chB>0,"+","-"); tot_sign<-ifelse(dTax_A>0,"+ (gain)","- (loss)")
  say("%-8.2f | %12.3e %12.3e | %12.3e %10s | %10.3f",tf,dTax_A,dTax_B,chB,tot_sign,ratio)
  rows[[as.character(tf)]]<-list(t_IR=tf,dTax_A=dTax_A,dTax_B=dTax_B,CPIE_A=CPIE_A,CPIE_B=CPIE_B,ratio=ratio,
                                 chA=chA,chB=chB,chC=chC,wse_switch_sign=wse_sign,total_sign=ifelse(dTax_A>0,"positive","negative"))
}
write_json(list(baseline_fiscal_tIR=tIR0,Delta_E_A=dE_A,N_A=N_A,Delta_tau=dtauB,grid=rows,elapsed_h=el()),
  file.path(SD,"fiscal_tir_sweep.json"),auto_unbox=T,pretty=T,digits=6)
writeLines(RPT,file.path(SD,"fiscal_tir_sweep_report.md"))
cat(sprintf("\n=== FISCAL t_IR SWEEP COMPLETE (%.2fh) ===\n",el()))
