# =============================================================================
# stabilised_fiscal.R -- numerically-sound cross-reform CPIE.
# FIX 1: marginal differencing -- dTax = (1/Rd) sum_i ext_i*(tax_i(o0)-tax_i(o1)),
#        subtracting per-worker BEFORE aggregating, so the ~3.3e11 gross never forms.
# FIX 2: Arm B Delta-tau pinned to revenue precision (uniroot tol 1e-9 on a tight
#        bracket) + explicit d(dTaxB)/d(dtau) sensitivity band.
# COSMETIC: na.rm in every channel sum; kappa-map key-type fixed.
# theta / allocations held at theta-hat; ONLY the revenue accounting changes.
# STOP if Arm A stabilised value diverges from -1.49e8 at t_IR=0.10.
# =============================================================================
SD<-"/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Structural_Estimation_tIR010"
suppressMessages(source(file.path(SD,"est_common.R"))); source(file.path(SD,"cost_dispersion.R")); source(file.path(SD,"chunked_solver.R"))
suppressMessages({library(jsonlite);library(dplyr)})
options(solver_ncores=4); NBATCH<-10; T0<-Sys.time(); Rd<-25
RPT<-c(); say<-function(...){l<-sprintf(...);cat(l,"\n");flush.console();RPT<<-c(RPT,l);writeLines(RPT,file.path(SD,"stabilised_fiscal_report.md"))}
el<-function()as.numeric(Sys.time()-T0,units="hours")
hb<-function(tag)write_json(list(tag=tag,elapsed_h=el()),file.path(SD,"Data/stab_heartbeat.json"),auto_unbox=T)
PN<-c("gamma_se","gamma_MH","phi","eta_w2","eta_se","S_L","S_H","tau","lambda_L","delta_sel")
j<-read_json(file.path(SD,"Data/theta_hat_full.json")); p<-sapply(PN,function(n)as.numeric(j$theta_hat[[n]]))
ca<-read_json(file.path(SD,"Data/calib_scalars_4state.json")); cb<-ca$calib
tIR0<-as.numeric(cb$t_IR); kap<-as.numeric(cb$kappa_reel); tau_soc<-as.numeric(cb$tau_soc); denom<-(1-kap)*(1-tIR0)
kmap<-unlist(cb$kappa_micro_map)                                   # COSMETIC: names are "1".."4"
ext<-ext_sigma(0.90); s2y<-ext$sigma_y_sq; dSE<-p["delta_sel"]
ap<-read_json(file.path(SD,"Data/ability_params_v3.json")); vo<-as.numeric(ap$scalars$varrho)
gm<-function(l,k)setNames(sapply(l,function(e){v<-e[[k]];if(is.null(v))NA else v}),sapply(l,function(e)e$cell))
muW<-gm(ap$wage_primary,"mu");sigW<-sqrt(gm(ap$wage_primary,"sigma_sq"));muSE<-gm(ap$entrepreneurial,"mu");sigSE<-sqrt(gm(ap$entrepreneurial,"sigma_SE_sq"))
a_of<-function(cl) ifelse(cl==1,0.71,ifelse(cl==2,0.50,ifelse(cl==3,0.34,0.34)))
say("=== STABILISED FISCAL === theta_hat_full.json ; fiscal t_IR0=%.3f ; start %s",tIR0,format(T0))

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
  a1<-1-a_of(acl); a1[!is.finite(a1)]<-0                          # unknown abatement class -> no IR reparam (keep baseline)
  ccSE<-d$rho_r_SE_i/denom; ccW<-d$rho_r_WSE_i/denom; ccSE[!is.finite(ccSE)]<-0; ccW[!is.finite(ccW)]<-0
  list(d=d,ex=ex,muYe=muYe,rsE_m=rsE_m,rsE_r=rsE_r,rW_m=rW_m,rW_r=rW_r,PRE=PRE,ratio=ratio,acl=acl,
       km=d$kappa_m_worker,w1=PRE$w1,w2=PRE$w2,muY=exp(d$log_aSE+0.5*s2y),pop=sum(ex)/Rd,a1=a1,ccSE=ccSE,ccW=ccW)
}
solve_o<-function(SL,SH,tauv,flip,fr){ thl<-list(gamma=p[1],gamma_MH=p[2],phi=p[3],eta_w_2=p[4],eta_se=p[5],S_L=SL,S_H=SH,tau=tauv,delta_SE=p[10])
  PU<-fr$PRE; if(flip) PU$barM<-fr$PRE$barM*fr$ratio
  o<-rescaleP(solve_inner_chunked(thl,fr$d,ext,pre=PU,nbatch=NBATCH)$out, p[9]); hb(sprintf("solve S=%g/%g tau=%.4f flip=%d at %.2fh",SL,SH,tauv,flip,el())); o }

# per-worker tax pieces at fiscal rate tf (vectors, NOT summed)
tax_vec<-function(o,fr,tf){ dt<-tf-tIR0
  rsE_m<-pmax(fr$rsE_m+dt*fr$a1,0); rsE_r<-pmax(fr$rsE_r+dt*(1-kap)*fr$ccSE,0)
  rW_m <-pmax(fr$rW_m +dt*fr$a1,0); rW_r <-pmax(fr$rW_r +dt*(1-kap)*fr$ccW ,0)
  Tw_W <-tau_soc*fr$w1*o$h_w1_in_W  + tf*0.9*fr$w1*o$h_w1_in_W
  Tw_WW<-tau_soc*(fr$w1*o$h_w1_in_WW+fr$w2*o$h_w2_in_WW) + tf*0.9*(fr$w1*o$h_w1_in_WW+fr$w2*o$h_w2_in_WW)
  wage_WSE<-tau_soc*fr$w1*o$h_w1_in_WSE + tf*0.9*fr$w1*o$h_w1_in_WSE
  toSE<-fr$muYe*o$h_se_in_SE; mSE<-o$regime_model_SE=="micro"; rSE<-ifelse(mSE,rsE_m,rsE_r); T_SE<-rSE*toSE
  toW<-fr$muYe*o$h_se_in_WSE; mWS<-o$regime_model_WSE=="micro"; rWS<-ifelse(mWS,rW_m,rW_r); ent_WSE<-rWS*toW
  wage<-o$P_W*Tw_W+o$P_WW*Tw_WW+o$P_WSE*wage_WSE; ent<-o$P_WSE*ent_WSE+o$P_SE*T_SE
  list(exptax=wage+ent, wage=wage, ent=ent, T_SE=T_SE, ent_WSE=ent_WSE, mSE=mSE, mWS=mWS) }

# FIX 1: marginal differencing (subtract per-worker BEFORE weighting/aggregating)
dTax_marg<-function(o0,o1,fr,tf){ v0<-tax_vec(o0,fr,tf); v1<-tax_vec(o1,fr,tf); sum(fr$ex*(v0$exptax-v1$exptax),na.rm=TRUE)/Rd }
# gross form kept only to demonstrate the cancellation
rev_gross<-function(o,fr,tf) sum(fr$ex*tax_vec(o,fr,tf)$exptax,na.rm=TRUE)/Rd
poolsum<-function(o,fr) (sum(fr$ex*o$P_SE,na.rm=TRUE)+sum(fr$ex*o$P_WSE,na.rm=TRUE))/sum(fr$ex)

# channels (na.rm everywhere), marginal form. o0=baseline, o1=reform/subsidy
channels<-function(o0,o1,fr,tf){ v0<-tax_vec(o0,fr,tf); v1<-tax_vec(o1,fr,tf)
  chA<-sum(fr$ex*(v0$wage-v1$wage),na.rm=TRUE)/Rd                                   # wage-revenue change
  chC<-sum(fr$ex*( o1$P_SE*v1$mSE*(v0$T_SE-v1$T_SE) + o1$P_WSE*v1$mWS*(v0$ent_WSE-v1$ent_WSE) ),na.rm=TRUE)/Rd  # micro scale-up
  entM<-sum(fr$ex*(v0$ent-v1$ent),na.rm=TRUE)/Rd; chB<-entM-chC                     # switch residual (W->SE)
  c(chA=chA,chB=chB,chC=chC) }

# Arm B: pin Delta-tau to revenue precision (tol 1e-9 on tight bracket)
solveArmB<-function(SL,SH,o0,dE_target,fr,lab){ pool0<-poolsum(o0,fr)
  fB<-function(dtau) poolsum(solve_o(SL,SH,p["tau"]+dtau,FALSE,fr),fr)-pool0-dE_target
  lo<-0.002; hi<-0.030; flo<-fB(lo); fhi<-fB(hi)
  if(flo*fhi>0){ hi<-0.20; fhi<-fB(hi); if(flo*fhi>0){ say("  [%s] Arm B cannot bracket on [0.002,0.20]",lab); return(NULL) } }
  rt<-uniroot(fB,c(lo,hi),tol=1e-9); dtau<-rt$root; ob<-solve_o(SL,SH,p["tau"]+dtau,FALSE,fr)
  list(ob=ob,dtau=dtau,entry_resid=poolsum(ob,fr)-pool0-dE_target) }

# ---- one full node: returns stabilised dTax_A, dTax_B, ratio at fiscal tf ----
node<-function(SL,SH,fr,tf,lab,perturb=FALSE){
  o0<-solve_o(SL,SH,p["tau"],FALSE,fr); o1<-solve_o(SL,SH,p["tau"],TRUE,fr)
  dE_A<-poolsum(o1,fr)-poolsum(o0,fr); N<-dE_A*fr$pop
  dTaxA_m<-dTax_marg(o0,o1,fr,tf); dTaxA_g<-rev_gross(o0,fr,tf)-rev_gross(o1,fr,tf)
  B<-solveArmB(SL,SH,o0,dE_A,fr,lab); if(is.null(B)) return(NULL)
  dTaxB_m<-dTax_marg(o0,B$ob,fr,tf); dTaxB_g<-rev_gross(o0,fr,tf)-rev_gross(B$ob,fr,tf)
  ch<-channels(o0,o1,fr,tf)
  CPIE_A<-dTaxA_m/N; CPIE_B<-dTaxB_m/(dE_A*fr$pop); ratio<-CPIE_A/CPIE_B
  res<-list(SL=SL,SH=SH,tf=tf,dE_A=dE_A,N=N,dtau=B$dtau,entry_resid=B$entry_resid,
            dTaxA_m=dTaxA_m,dTaxA_g=dTaxA_g,dTaxB_m=dTaxB_m,dTaxB_g=dTaxB_g,
            CPIE_A=CPIE_A,CPIE_B=CPIE_B,ratio=ratio,chA=ch["chA"],chB=ch["chB"],chC=ch["chC"],o0=o0,o1=o1,ob=B$ob)
  if(perturb){ ps<-c(-1e-5,-1e-6,1e-6,1e-5); sens<-sapply(ps,function(dd){ ob<-solve_o(SL,SH,p["tau"]+B$dtau+dd,FALSE,fr); dTax_marg(o0,ob,fr,tf) })
    res$perturb<-setNames(sens,as.character(ps)) }
  res }

#=================== PART A: estimate node, diagnostic ===================
say("\n===== PART A: ESTIMATE NODE (S_L=%.1f S_H=%.1f), t_IR=%.2f =====",p["S_L"],p["S_H"],tIR0)
FR<-make_frame(0.07); say("frame ready %.2fh (%d rows)",el(),nrow(FR$d))
# COSMETIC self-check (key-type fixed): use per-worker kappa_m_worker directly, not the kmap lookup
reck<-FR$km+tIR0*FR$a1; mrow<-FR$acl%in%c(1,2,3)&is.finite(reck)&is.finite(FR$rsE_m)
say("linearity self-check: n_micro_rows=%d ; max|rsE_m-(kappa_m+tIR0*(1-a))|=%.3e (expect ~0 => collected rate exactly linear in t_IR)",sum(mrow),if(any(mrow))max(abs(FR$rsE_m-reck)[mrow]) else NA)
A<-node(p["S_L"],p["S_H"],FR,tIR0,"estimate",perturb=TRUE)
say("dTax_A: marginal=%.6e  gross(R0-R1)=%.6e  |diff|=%.3e (must agree; ~ -1.49e8)",A$dTaxA_m,A$dTaxA_g,abs(A$dTaxA_m-A$dTaxA_g))
if(abs(A$dTaxA_m - (-1.49e8)) > 0.05*1.49e8){ say("\n[STOP] Arm A stabilised value %.4e diverges from -1.49e8 by >5%%. Halting per instruction.",A$dTaxA_m); quit(save="no",status=1) }
say("Arm A OK. dE_A=%+.6f N=%.0f",A$dE_A,A$N)
say("Arm B: Delta_tau=%.7f  entry_resid=%.3e  (bracket [0.002,0.030], uniroot tol 1e-9)",A$dtau,A$entry_resid)
say("dTax_B: marginal=%.6e  gross(R0-RB)=%.6e  |diff|=%.3e",A$dTaxB_m,A$dTaxB_g,abs(A$dTaxB_m-A$dTaxB_g))
say("dTax_B sensitivity to Delta_tau (marginal, oB re-solved at dtau+delta):")
for(nm in names(A$perturb)) say("   dtau %+.0e -> dTax_B=%.6e",as.numeric(nm),A$perturb[nm])
say("channels (na.rm fixed): chA(wage)=%.4e  chB(W->SE switch)=%.4e  chC(scale-up)=%.4e ; A+B+C=%.4e vs dTax_A=%.4e",
    A$chA,A$chB,A$chC,A$chA+A$chB+A$chC,A$dTaxA_m)
# ---- SIGN CONVENTION (explicit) ----
R0<-rev_gross(A$o0,FR,tIR0); R1<-rev_gross(A$o1,FR,tIR0); RB<-rev_gross(A$ob,FR,tIR0)
say("\n--- SIGN CONVENTION (dTax = R0 - R1) ---")
say("Arm A: R0=%.6e  R1=%.6e  dTax_A=R0-R1=%.6e",R0,R1,R0-R1)
say("  => R1 %s R0 ; the M-reform %s revenue by %.3e euros at t_IR=0.10",
    ifelse(R1>R0,">","<"), ifelse(R0-R1<0,"RAISES (collects more)","FORGOES (collects less)"), abs(R0-R1))
say("Arm B: R0=%.6e  RB=%.6e  dTax_B=R0-RB=%.6e => tau-subsidy %s revenue by %.3e",
    R0,RB,R0-RB, ifelse(R0-RB<0,"RAISES","FORGOES"), abs(R0-RB))
say("CPIE_A=%.2f CPIE_B=%.2f ratio=%.4f",A$CPIE_A,A$CPIE_B,A$ratio)

#=================== PART B: fixed-cost band, t_IR=0.10 ===================
say("\n===== PART B: FIXED-COST BAND, t_IR=%.2f (stabilised dTax_B + ratio) =====",tIR0)
BAND<-list(c(100,250),c(195,360),c(300,450),c(400,550)); bres<-list()
for(S in BAND){ lab<-sprintf("S=(%g,%g)",S[1],S[2]); say("-- %s solving at %.2fh --",lab,el())
  nd<-node(S[1],S[2],FR,tIR0,lab); if(is.null(nd)){say("  %s FAILED",lab);next}
  bres[[lab]]<-nd
  say("%-14s dTax_B=%+.4e (sign %s) dtau=%.6f resid=%.1e | dTax_A=%+.4e ratio=%.3f",
      lab,nd$dTaxB_m,ifelse(nd$dTaxB_m>0,"+","-"),nd$dtau,nd$entry_resid,nd$dTaxA_m,nd$ratio) }
rr<-sapply(bres,function(x)x$ratio); dB<-sapply(bres,function(x)x$dTaxB_m)
say("BAND dTax_B range=[%.3e, %.3e] ; all same sign=%s",min(dB),max(dB),all(dB>0)||all(dB<0))
say("BAND ratio range=[%.3f, %.3f]",min(rr),max(rr))

#=================== PART C: t_IR sweep (reuse estimate-node solves) ===================
say("\n===== PART C: t_IR SWEEP {0.05,0.10,0.15,0.20} (estimate node, solve fixed) =====")
swr<-list(); for(tf in c(0.05,0.10,0.15,0.20)){ dA<-dTax_marg(A$o0,A$o1,FR,tf); dB<-dTax_marg(A$o0,A$ob,FR,tf)
  N<-A$dE_A*FR$pop; rt<-(dA/N)/(dB/N); swr[[as.character(tf)]]<-c(dA=dA,dB=dB,ratio=rt)
  say("t_IR=%.2f  dTax_A=%+.5e  dTax_B=%+.5e  ratio=%+.4f",tf,dA,dB,rt) }
sg<-sapply(swr,function(x)sign(x["ratio"])); say("t_IR-sweep ratio sign stable=%s (signs: %s)",length(unique(sg))==1,paste(sg,collapse=","))

#=================== PART D: sigma_cost band, t_IR=0.10 ===================
say("\n===== PART D: sigma_cost BAND {0.05,0.07,0.09}, estimate node, t_IR=%.2f =====",tIR0)
scres<-list("0.07"=A)
for(sc in c(0.05,0.09)){ say("-- sigma_cost=%.2f building frame + solving at %.2fh --",sc,el())
  fr2<-make_frame(sc); nd<-node(p["S_L"],p["S_H"],fr2,tIR0,sprintf("sc=%.2f",sc)); if(is.null(nd)){say("  sc=%.2f FAILED",sc);next}
  scres[[as.character(sc)]]<-nd }
for(k in c("0.05","0.07","0.09")){ x<-scres[[k]]; if(is.null(x))next
  say("sigma_cost=%s dTax_A=%+.4e CPIE_A=%.1f | dTax_B=%+.4e ratio=%.3f",k,x$dTaxA_m,x$CPIE_A,x$dTaxB_m,x$ratio) }

#=================== VERDICT ===================
say("\n===== VERDICT =====")
alldB<-c(dB, sapply(bres,function(x)x$dTaxB_m)); onesign<-all(alldB>0)||all(alldB<0)
say("dTax_B: estimate=%.3e ; band range=[%.3e,%.3e] ; robustly one sign=%s",A$dTaxB_m,min(sapply(bres,function(x)x$dTaxB_m)),max(sapply(bres,function(x)x$dTaxB_m)),all(sapply(bres,function(x)x$dTaxB_m)>0)||all(sapply(bres,function(x)x$dTaxB_m)<0))
write_json(list(estimate=A[c("dTaxA_m","dTaxB_m","dtau","entry_resid","CPIE_A","CPIE_B","ratio","chA","chB","chC")],
  perturb=A$perturb, band=lapply(bres,function(x)x[c("SL","SH","dTaxA_m","dTaxB_m","dtau","ratio")]),
  tir_sweep=swr, sigma_cost=lapply(scres,function(x)x[c("dTaxA_m","dTaxB_m","CPIE_A","ratio")]),
  R0=R0,R1=R1,RB=RB, elapsed_h=el()),
  file.path(SD,"stabilised_fiscal.json"),auto_unbox=TRUE,pretty=TRUE,digits=6)
say("=== STABILISED FISCAL COMPLETE (%.2fh) ===",el())
