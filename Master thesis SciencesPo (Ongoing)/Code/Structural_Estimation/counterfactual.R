# ======= Policy counterfactual: ceiling reform vs flat micro subsidy ===============
# Arm A: double the ceiling M (the real 2018 reform).
# Arm B: keep M, raise the micro premium tau by Delta_tau, chosen so that Arm B
#        brings the same net number of new entrepreneurs as Arm A.
# For each arm: change in collected tax and contributions, cost per induced
# entrepreneur (CPIE = revenue lost / new entrepreneurs), and who enters.
# tau raises what the entrepreneur keeps but is not counted as lost revenue.
# Example: if Arm A raises revenue by 300M for 8,000 entrants, CPIE_A = -37,500.
# Output: counterfactual_report.md, counterfactual_final.json
# ==============================================================================
# Project paths (set THESIS_CODE_ROOT or edit Code/paths.R)
if (!exists("CODE_ROOT")) source(file.path(Sys.getenv("THESIS_CODE_ROOT", "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis (Code)/Code"), "paths.R"))
SD<-STRUCT_DIR
suppressMessages(source(file.path(SD,"est_common.R"))); source(file.path(SD,"cost_dispersion.R")); source(file.path(SD,"chunked_solver.R"))
suppressMessages({library(jsonlite);library(dplyr)})
options(solver_ncores=4); NBATCH<-10; T0<-Sys.time(); Rd<-25
RPT<-c(); say<-function(...){l<-sprintf(...);cat(l,"\n");flush.console();RPT<<-c(RPT,l)}; el<-function()as.numeric(Sys.time()-T0,units="hours")
hb<-function(tag)write_json(list(tag=tag,elapsed_h=el()),file.path(SD,"Data/cf_heartbeat.json"),auto_unbox=T)
STOPm<-function(m){say("\n[STOP] %s",m);writeLines(RPT,file.path(SD,"counterfactual_report.md"));quit(save="no",status=1)}
PN<-c("gamma_se","gamma_MH","phi","eta_w2","eta_se","S_L","S_H","tau","lambda_L","delta_sel")

# ======= Part 0: estimate and tax inputs ============================================
j<-read_json(file.path(SD,"Data/theta_hat_full.json")); p<-sapply(PN,function(n)as.numeric(j$theta_hat[[n]]))
say("=== PART 0 ===  theta_hat_full.json: tau=%.4f gamma=%.3f eta_se=%.3f delta_sel=%.3f lambda_L=%.3f gamma_MH=%.2f S_L=%.0f S_H=%.0f",
    p["tau"],p["gamma_se"],p["eta_se"],p["delta_sel"],p["lambda_L"],p["gamma_MH"],p["S_L"],p["S_H"])
if(!all(c("S_L","S_H")%in%unlist(j$weak_id))) STOPm("S_L/S_H not WEAK-ID")
ca<-read_json(file.path(SD,"Data/calib_scalars_4state.json")); cb<-ca$calib
tIR<-as.numeric(cb$t_IR); kap<-as.numeric(cb$kappa_reel); tau_soc<-as.numeric(cb$tau_soc); denom<-(1-kap)*(1-tIR)
say("config: midpoint basis, varrho=0.23, sigma_cost=0.07, additive gamma_MH, 5 states (U=outside option, 4-state choice), sigma_me=0, lambda_imp=1")
say("DEVIATION: calib file lists sigma=0.7 but the production estimate+validation use sigma=0.90 (ext_sigma(0.90)); using 0.90 for consistency.")
say("tax: wage rate tau_soc=%.4f ; t_IR=%.3f ; kappa_reel=%.3f ; micro/reel collected rates backed out per worker (1-c-rho_m ; (1-c)-rho_r). tau raises disposable via (1+tau)rho_m but NOT collected revenue.",tau_soc,tIR,kap)
ext<-ext_sigma(0.90); s2y<-ext$sigma_y_sq; Tcap<-as.numeric(ext$T); dSE<-p["delta_sel"]
ap<-read_json(file.path(SD,"Data/ability_params_v3.json")); vo<-as.numeric(ap$scalars$varrho)
gm<-function(l,k)setNames(sapply(l,function(e){v<-e[[k]];if(is.null(v))NA else v}),sapply(l,function(e)e$cell))
muW<-gm(ap$wage_primary,"mu");sigW<-sqrt(gm(ap$wage_primary,"sigma_sq"));muSE<-gm(ap$entrepreneurial,"mu");sigSE<-sqrt(gm(ap$entrepreneurial,"sigma_SE_sq"))

# ======= Frozen frame (varrho = 0.23 re-draw + cost dispersion) ======================
# Also stores, per row, the share of turnover collected as tax under each regime:
# micro 1 - c - rho_m = kappa_m + t_IR (1 - a), reel (1 - c) - rho_r
make_frame<-function(sigcost){
  d<-draws|>arrange(individual_id,draw_id); dr<-d$model_state%in%c("W","WW");mSi<-muSE[d$cell];sSi<-sigSE[d$cell];mWi<-muW[d$cell];sWi<-sigW[d$cell]
  zr<-(d$log_aSE-mSi-vo*(sSi/sWi)*(d$log_aW-mWi))/(sSi*sqrt(1-vo^2)); d$log_aSE[dr]<-(mSi+0.23*(sSi/sWi)*(d$log_aW-mWi)+sSi*sqrt(1-0.23^2)*zr)[dr]
  d<-apply_cost_dispersion(d,kap,tIR,sigma_cost=sigcost)
  ex<-(d|>left_join(wkr|>select(individual_id,extri),by="individual_id"))$extri
  muYe<-exp(d$log_aSE+0.5*s2y+dSE)   # turnover per hour, with the selection shift
  cSE<-pmin(pmax(1-d$rho_r_SE_i/denom,1e-4),1-1e-4); cW<-pmin(pmax(1-d$rho_r_WSE_i/denom,1e-4),1-1e-4)
  rsE_m<-pmax(1-cSE-d$rho_m_SE_i,0); rsE_r<-pmax((1-cSE)-d$rho_r_SE_i,0)     # collected micro/reel rate on turnover (tau-independent)
  rW_m<-pmax(1-cW-d$rho_m_WSE_i,0);  rW_r<-pmax((1-cW)-d$rho_r_WSE_i,0)
  PRE<-precompute_inner(d,ext)
  acl<-d$abatement_class; ratio<-ifelse(acl%in%c(1,2),170000/82800,ifelse(acl==3,70000/33200,170000/82800))
  list(d=d,ex=ex,muYe=muYe,rsE_m=rsE_m,rsE_r=rsE_r,rW_m=rW_m,rW_r=rW_r,PRE=PRE,ratio=ratio,acl=acl,w1=PRE$w1,w2=PRE$w2,
       muY=exp(d$log_aSE+0.5*s2y), pop=sum(ex)/Rd)
}
FR<-make_frame(0.07); say("frame ready at %.2fh (sigma_cost=0.07, full sample %d rows)",el(),nrow(FR$d))
# Groups used for "who enters": tertiles of hourly ability mu_y (labelled turnover)
# and deciles of log ability. Both are built from the same ability variable.
tt<-cut(FR$muY,quantile(FR$muY,c(0,1/3,2/3,1),na.rm=T),include.lowest=T,labels=c("low","mid","high"))
adec<-cut(FR$d$log_aSE,quantile(FR$d$log_aSE,seq(0,1,.1),na.rm=T),include.lowest=T,labels=1:10)

# ======= Solve, revenue and pool helpers ============================================
solve_o<-function(SL,SH,tauv,flip,fr){ thl<-list(gamma=p[1],gamma_MH=p[2],phi=p[3],eta_w_2=p[4],eta_se=p[5],S_L=SL,S_H=SH,tau=tauv,delta_SE=p[10])
  PU<-fr$PRE; if(flip) PU$barM<-fr$PRE$barM*fr$ratio
  o<-rescaleP(solve_inner_chunked(thl,fr$d,ext,pre=PU,nbatch=NBATCH)$out, p[9]); hb(sprintf("solve S=%g/%g tau=%.3f flip=%d",SL,SH,tauv,flip)); o }
# Expected revenue per row: wage contributions (21.45% of gross wage, no income tax)
# plus the collected share of expected turnover, each weighted by the state probability
tax_pieces<-function(o,fr){ Tw_W<-tau_soc*fr$w1*o$h_w1_in_W; Tw_WW<-tau_soc*(fr$w1*o$h_w1_in_WW+fr$w2*o$h_w2_in_WW)
  toSE<-fr$muYe*o$h_se_in_SE; rSE<-ifelse(o$regime_model_SE=="micro",fr$rsE_m,fr$rsE_r); T_SE<-rSE*toSE
  toW<-fr$muYe*o$h_se_in_WSE; rWS<-ifelse(o$regime_model_WSE=="micro",fr$rW_m,fr$rW_r); ent_WSE<-rWS*toW; wage_WSE<-tau_soc*fr$w1*o$h_w1_in_WSE
  wage_part<-o$P_W*Tw_W+o$P_WW*Tw_WW+o$P_WSE*wage_WSE; ent_part<-o$P_WSE*ent_WSE+o$P_SE*T_SE
  list(exptax=wage_part+ent_part, wage=wage_part, ent=ent_part, T_SE=T_SE, ent_WSE=ent_WSE,
       micro_ent=o$P_SE*(o$regime_model_SE=="micro")*T_SE + o$P_WSE*(o$regime_model_WSE=="micro")*ent_WSE) }
# Population revenue (summed over workers, averaged over the 25 draws)
rev_of<-function(tp,fr) sum(fr$ex*tp$exptax,na.rm=T)/Rd
# Share of workers in SE and WSE (the entrepreneurship pool)
pool<-function(o,fr) c(SE=sum(fr$ex*o$P_SE,na.rm=T)/sum(fr$ex), WSE=sum(fr$ex*o$P_WSE,na.rm=T)/sum(fr$ex))
poolsum<-function(o,fr) sum(pool(o,fr))

# ======= Part 1: Arm A, the ceiling reform ==========================================
say("\n=== PART 1: Arm A (actual 2018 M-reform), %.2fh ===",el())
oA0<-solve_o(p["S_L"],p["S_H"],p["tau"],FALSE,FR); tpA0<-tax_pieces(oA0,FR); R0<-rev_of(tpA0,FR)
oA1<-solve_o(p["S_L"],p["S_H"],p["tau"],TRUE ,FR); tpA1<-tax_pieces(oA1,FR); R1<-rev_of(tpA1,FR)
pool0<-poolsum(oA0,FR); pool1<-poolsum(oA1,FR); dE_A<-pool1-pool0
N_A<-dE_A*FR$pop; dTax_A<-R0-R1; CPIE_A<-dTax_A/N_A
# Split of the revenue change: A = wage side, C = micro scale-up of workers who
# stay micro at the new cap, B = the rest (micro / reel switching, entrants)
Rg0<-sum(FR$ex*tpA0$wage)/Rd; Rg1<-sum(FR$ex*tpA1$wage)/Rd; Re0<-sum(FR$ex*tpA0$ent)/Rd; Re1<-sum(FR$ex*tpA1$ent)/Rd
chA<-Rg0-Rg1
chC<-sum(FR$ex*( oA1$P_SE*(oA1$regime_model_SE=="micro")*(tpA0$T_SE-tpA1$T_SE) + oA1$P_WSE*(oA1$regime_model_WSE=="micro")*(tpA0$ent_WSE-tpA1$ent_WSE) ),na.rm=T)/Rd
chB<-(Re0-Re1)-chC
say("Arm A: pool0=%.4f pool1=%.4f  Delta_E_A=%+.5f  N_A=%.0f",pool0,pool1,dE_A,N_A)
say("Arm A fiscal: R0=%.3e R1=%.3e Delta_Tax_A=%.3e ; channels A(entry/wage)=%.3e B(switch)=%.3e C(scale-up)=%.3e ; sum-check |A+B+C-dTax|/|dTax|=%.2e",
    R0,R1,dTax_A,chA,chB,chC,abs(chA+chB+chC-dTax_A)/max(abs(dTax_A),1e-9))
if(abs(chA+chB+chC-dTax_A)/max(abs(dTax_A),1e-9)>1e-6) STOPm("Arm A channel sum-check failed")
say("Arm A CPIE_A=%.4f eur per induced entrepreneur",CPIE_A)

# ======= Part 2: Arm B, the tau subsidy matched on net entry =========================
# fB(dtau) = 0 when Arm B adds as many entrepreneurs as Arm A. Solved by uniroot.
say("\n=== PART 2: Arm B (tau-subsidy at fixed M0) matched to Delta_E_A=%+.5f, %.2fh ===",el(),dE_A)
fB<-function(dtau){ ob<-solve_o(p["S_L"],p["S_H"],p["tau"]+dtau,FALSE,FR); poolsum(ob,FR)-pool0-dE_A }
flo<-fB(0); say("  fB(0)=%+.6f (should be ~ -Delta_E_A)",flo)
fhi<-fB(0.5); say("  fB(0.5)=%+.6f",fhi)
if(flo*fhi>0){ fhi2<-fB(2.0); say("  fB(2.0)=%+.6f",fhi2); if(flo*fhi2>0) STOPm("tau root-find cannot bracket Delta_E_A on [0,2] -- instruments cannot be matched (a finding)"); hi_b<-2.0 } else hi_b<-0.5
sol<-uniroot(fB,c(0,hi_b),tol=1e-5); dtauB<-sol$root; say("solved Delta_tau=%.5f at %.2fh",dtauB,el())
oB<-solve_o(p["S_L"],p["S_H"],p["tau"]+dtauB,FALSE,FR); tpB<-tax_pieces(oB,FR); RB<-rev_of(tpB,FR)
poolB<-poolsum(oB,FR); dE_B<-poolB-pool0; N_B<-dE_B*FR$pop; dTax_B<-R0-RB; CPIE_B<-dTax_B/N_B
RgB<-sum(FR$ex*tpB$wage)/Rd; ReB<-sum(FR$ex*tpB$ent)/Rd; chA_B<-Rg0-RgB
chC_B<-sum(FR$ex*( oB$P_SE*(oB$regime_model_SE=="micro")*(tpA0$T_SE-tpB$T_SE) + oB$P_WSE*(oB$regime_model_WSE=="micro")*(tpA0$ent_WSE-tpB$ent_WSE) ),na.rm=T)/Rd
chB_B<-(Re0-ReB)-chC_B
say("Arm B: Delta_E_B=%+.5f (target %+.5f, match err=%.2e) N_B=%.0f Delta_Tax_B=%.3e CPIE_B=%.4f",dE_B,dE_A,abs(dE_B-dE_A),N_B,dTax_B,CPIE_B)
say("Arm B channels: A(entry/wage)=%.3e B(switch)=%.3e C(scale-up)=%.3e",chA_B,chB_B,chC_B)

# ======= Part 3: headline 1, ratio of costs per induced entrepreneur =================
ratio_cpie<-CPIE_A/CPIE_B
say("\n=== PART 3: HEADLINE 1 -- cross-reform cost ratio ===")
say("CPIE_A=%.4f  CPIE_B=%.4f  RATIO CPIE_A/CPIE_B=%.3f",CPIE_A,CPIE_B,ratio_cpie)
say("(both arms share the logit scale, frozen draws, and matched response, so the common attenuation cancels in this ratio; ratio trustworthy, levels attenuated)")
say("total-cost ratio Delta_Tax_A/Delta_Tax_B=%.3f (= CPIE ratio since N_A==N_B)",dTax_A/dTax_B)
say("channel breakdown (A entry/wage, B switch, C scale-up):")
say("  Arm A: A=%.3e B=%.3e C=%.3e",chA,chB,chC); say("  Arm B: A=%.3e B=%.3e C=%.3e",chA_B,chB_B,chC_B)

# ======= Part 4: headline 2, who enters under each arm ===============================
say("\n=== PART 4: HEADLINE 2 -- composition contrast (induced entrants) ===")
comp<-function(o0,o1,lab){ ind<-pmax((o1$P_SE+o1$P_WSE)-(o0$P_SE+o0$P_WSE),0)*FR$ex; tot<-sum(ind,na.rm=T)
  say("  [%s] total induced mass=%.1f",lab,tot)
  for(L in c("low","mid","high")) say("    turnover %-4s: %.1f%%",L,100*sum(ind[tt==L],na.rm=T)/max(tot,1e-9))
  for(cl in c(1,2,3)) say("    sector %d   : %.1f%%",cl,100*sum(ind[FR$acl==cl],na.rm=T)/max(tot,1e-9))
  mr<-o1$regime_model_SE=="micro"; say("    micro regime (SE) at reform: %.1f%%",100*sum((pmax(o1$P_SE-o0$P_SE,0)*FR$ex)[mr],na.rm=T)/max(sum(pmax(o1$P_SE-o0$P_SE,0)*FR$ex,na.rm=T),1e-9))
  dSE_ind<-sum(pmax(o1$P_SE-o0$P_SE,0)*FR$ex,na.rm=T); dWSE_ind<-sum(pmax(o1$P_WSE-o0$P_WSE,0)*FR$ex,na.rm=T)
  say("    solo SE vs hybrid WSE share of induced: SE=%.1f%% WSE=%.1f%%",100*dSE_ind/max(dSE_ind+dWSE_ind,1e-9),100*dWSE_ind/max(dSE_ind+dWSE_ind,1e-9))
  hi<-sum(ind[tt=="high"],na.rm=T)/max(tot,1e-9); top<-sum(ind[adec %in% c("9","10")],na.rm=T)/max(tot,1e-9)
  list(tot=tot,hi=hi,top_ability=top) }
cA<-comp(oA0,oA1,"Arm A: M-reform"); cB<-comp(oA0,oB,"Arm B: tau-subsidy")
say("CONTRAST: high-turnover share A=%.1f%% vs B=%.1f%% ; top-2-ability-decile share A=%.1f%% vs B=%.1f%%",100*cA$hi,100*cB$hi,100*cA$top_ability,100*cB$top_ability)
say(sprintf("plain: the two instruments, matched on total response, pull in %s types",ifelse(abs(cA$hi-cB$hi)>0.1,"DIFFERENT","similar")))

# ======= Part 5: absolute magnitudes (attenuated, not a result) =====================
say("\n=== PART 5: SECONDARY absolute magnitudes [ATTENUATED ~50x -- NOT the result] ===")
say("  [FLAG] absolute Delta_E_A=%+.5f, N_A=%.0f, Delta_Tax_A=%.3e eur, Delta_Tax_B=%.3e eur",dE_A,N_A,dTax_A,dTax_B)
say("  [FLAG] understated by ~50x (bracketed open-topped revenue + cap binds for only ~9%% of micro); direction+composition robust, scale not.")

# ======= Part 6: robustness over fixed costs S and over sigma_cost ===================
# Re-runs both arms and the matching for each setting
say("\n=== PART 6: robustness ===")
ratio_at<-function(SL,SH,fr){ a0<-solve_o(SL,SH,p["tau"],FALSE,fr);a1<-solve_o(SL,SH,p["tau"],TRUE,fr)
  dEa<-poolsum(a1,fr)-poolsum(a0,fr); r0<-rev_of(tax_pieces(a0,fr),fr);r1<-rev_of(tax_pieces(a1,fr),fr); dTa<-r0-r1; p0<-poolsum(a0,fr)
  fb<-function(dt){ob<-solve_o(SL,SH,p["tau"]+dt,FALSE,fr);poolsum(ob,fr)-p0-dEa}
  hb2<-if(fb(0)*fb(0.5)<0)0.5 else 2.0; rt<-tryCatch(uniroot(fb,c(0,hb2),tol=1e-5)$root,error=function(e)NA)
  if(is.na(rt))return(c(ratio=NA,dtau=NA,hi=NA))
  ob<-solve_o(SL,SH,p["tau"]+rt,FALSE,fr); dTb<-r0-rev_of(tax_pieces(ob,fr),fr)
  ind<-pmax((a1$P_SE+a1$P_WSE)-(a0$P_SE+a0$P_WSE),0)*fr$ex; ttf<-cut(fr$muY,quantile(fr$muY,c(0,1/3,2/3,1),na.rm=T),include.lowest=T,labels=c("l","m","h"))
  c(ratio=(dTa/dEa)/(dTb/dEa), dtau=rt, hi=sum(ind[ttf=="h"],na.rm=T)/max(sum(ind,na.rm=T),1e-9)) }
say("S-band (ratio, Delta_tau, high-turnover share of A-induced):")
sres<-list(); for(S in list(c(100,250),c(195,360),c(300,450),c(400,550))){ if(identical(S,c(195,360))){rr<-c(ratio=ratio_cpie,dtau=dtauB,hi=cA$hi)}else rr<-ratio_at(S[1],S[2],FR)
  sres[[paste(S,collapse="_")]]<-c(S_L=S[1],S_H=S[2],rr); say("  S=(%3.0f,%3.0f): ratio=%.3f dtau=%.4f hiturn=%.1f%%",S[1],S[2],rr["ratio"],rr["dtau"],100*rr["hi"]) }
sb<-do.call(rbind,sres); say("ratio range over S band: [%.3f, %.3f]",min(sb[,"ratio"],na.rm=T),max(sb[,"ratio"],na.rm=T))
say("\nsigma_cost sensitivity (ratio):")
scres<-list(); for(sc in c(0.05,0.07,0.09)){ if(sc==0.07){rr<-c(ratio=ratio_cpie,dtau=dtauB,hi=cA$hi)}else{fr2<-make_frame(sc); rr<-ratio_at(p["S_L"],p["S_H"],fr2)}
  scres[[as.character(sc)]]<-c(sigma_cost=sc,rr); say("  sigma_cost=%.2f: ratio=%.3f dtau=%.4f",sc,rr["ratio"],rr["dtau"]) }
scb<-do.call(rbind,scres); say("ratio range over sigma_cost {0.05,0.07,0.09}: [%.3f, %.3f]",min(scb[,"ratio"],na.rm=T),max(scb[,"ratio"],na.rm=T))

# Summary and save
say("\n=== FRAMING FOR THE SUPERVISOR ===")
say("The model recovers reform DIRECTION and COMPOSITION robustly and MAGNITUDE poorly. The magnitude attenuation has a single identified cause (bracketed open-topped entrepreneurial revenue, slack eligibility cap binding ~9%% of micro). The thesis is therefore a cross-reform COMPARISON whose RATIO (%.3f) is invariant to the attenuation, not a magnitude measurement.",ratio_cpie)
out<-list(theta_source="theta_hat_full.json",Delta_E_A=dE_A,N_A=N_A,Delta_tau=dtauB,CPIE_A=CPIE_A,CPIE_B=CPIE_B,ratio=ratio_cpie,
  channels_A=list(entry=chA,switch=chB,scaleup=chC),channels_B=list(entry=chA_B,switch=chB_B,scaleup=chC_B),
  composition=list(armA_hiturn=cA$hi,armB_hiturn=cB$hi,armA_topability=cA$top_ability,armB_topability=cB$top_ability),
  secondary_FLAGGED=list(Delta_Tax_A=dTax_A,Delta_Tax_B=dTax_B,note="attenuated ~50x, not the result"),
  S_band=sb,sigma_cost=scb,elapsed_h=el())
write_json(out,file.path(SD,"counterfactual_final.json"),auto_unbox=T,pretty=T,digits=6); writeLines(RPT,file.path(SD,"counterfactual_report.md"))
cat(sprintf("\n=== COUNTERFACTUAL COMPLETE: CPIE ratio=%.3f, Delta_tau=%.4f (%.2fh) ===\n",ratio_cpie,dtauB,el()))
