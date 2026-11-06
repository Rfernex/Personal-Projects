# diag_dTaxB.R -- DIAGNOSIS ONLY (nothing in the pipeline changes).
# Why is dTax_B near zero? Decompose both arms into entry (composition) vs
# revaluation (same-state), and profile the induced entrants (turnover, sector,
# tax before/after). Estimate node, t_IR=0.10. tau enters ONLY (1+tau)*rho_m
# (disposable) and NEVER the collected-revenue rate rsE_m/rsE_r -- verified in code.
SD<-"/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Structural_Estimation_tIR010"
suppressMessages(source(file.path(SD,"est_common.R"))); source(file.path(SD,"cost_dispersion.R")); source(file.path(SD,"chunked_solver.R"))
suppressMessages({library(jsonlite);library(dplyr)})
options(solver_ncores=4); NBATCH<-10; T0<-Sys.time(); Rd<-25
say<-function(...)cat(sprintf(...),"\n"); el<-function()as.numeric(Sys.time()-T0,units="hours")
PN<-c("gamma_se","gamma_MH","phi","eta_w2","eta_se","S_L","S_H","tau","lambda_L","delta_sel")
j<-read_json(file.path(SD,"Data/theta_hat_full.json")); p<-sapply(PN,function(n)as.numeric(j$theta_hat[[n]]))
ca<-read_json(file.path(SD,"Data/calib_scalars_4state.json")); cb<-ca$calib
tIR0<-as.numeric(cb$t_IR); kap<-as.numeric(cb$kappa_reel); tau_soc<-as.numeric(cb$tau_soc); denom<-(1-kap)*(1-tIR0)
ext_s<-ext_sigma(0.90); s2y<-ext_s$sigma_y_sq; dSE<-p["delta_sel"]
ap<-read_json(file.path(SD,"Data/ability_params_v3.json")); vo<-as.numeric(ap$scalars$varrho)
gm<-function(l,k)setNames(sapply(l,function(e){v<-e[[k]];if(is.null(v))NA else v}),sapply(l,function(e)e$cell))
muW<-gm(ap$wage_primary,"mu");sigW<-sqrt(gm(ap$wage_primary,"sigma_sq"));muSE<-gm(ap$entrepreneurial,"mu");sigSE<-sqrt(gm(ap$entrepreneurial,"sigma_SE_sq"))
a_of<-function(cl) ifelse(cl==1,0.71,ifelse(cl==2,0.50,ifelse(cl==3,0.34,0.34)))
dtauB<-0.0097720   # matched subsidy from PART A (estimate node)

d<-draws|>arrange(individual_id,draw_id); dr<-d$model_state%in%c("W","WW");mSi<-muSE[d$cell];sSi<-sigSE[d$cell];mWi<-muW[d$cell];sWi<-sigW[d$cell]
zr<-(d$log_aSE-mSi-vo*(sSi/sWi)*(d$log_aW-mWi))/(sSi*sqrt(1-vo^2)); d$log_aSE[dr]<-(mSi+0.23*(sSi/sWi)*(d$log_aW-mWi)+sSi*sqrt(1-0.23^2)*zr)[dr]
d<-apply_cost_dispersion(d,kap,tIR0,sigma_cost=0.07)
ex<-(d|>left_join(wkr|>select(individual_id,extri),by="individual_id"))$extri
muYe<-exp(d$log_aSE+0.5*s2y+dSE)
cSE<-pmin(pmax(1-d$rho_r_SE_i/denom,1e-4),1-1e-4); cW<-pmin(pmax(1-d$rho_r_WSE_i/denom,1e-4),1-1e-4)
rsE_m<-pmax(1-cSE-d$rho_m_SE_i,0); rsE_r<-pmax((1-cSE)-d$rho_r_SE_i,0)
rW_m<-pmax(1-cW-d$rho_m_WSE_i,0);  rW_r<-pmax((1-cW)-d$rho_r_WSE_i,0)
PRE<-precompute_inner(d,ext_s); ratioM<-ifelse(d$abatement_class%in%c(1,2),170000/82800,ifelse(d$abatement_class==3,70000/33200,170000/82800))
w1<-PRE$w1; w2<-PRE$w2; acl<-d$abatement_class; pop<-sum(ex)/Rd
say("=== diag_dTaxB : estimate node S=(%.1f,%.1f) t_IR=%.2f ; pop=%.0f ; %d rows ===",p["S_L"],p["S_H"],tIR0,pop,nrow(d))

solve_o<-function(tauv,flip){ thl<-list(gamma=p[1],gamma_MH=p[2],phi=p[3],eta_w_2=p[4],eta_se=p[5],S_L=p["S_L"],S_H=p["S_H"],tau=tauv,delta_SE=p[10])
  PU<-PRE; if(flip) PU$barM<-PRE$barM*ratioM
  rescaleP(solve_inner_chunked(thl,d,ext_s,pre=PU,nbatch=NBATCH)$out, p[9]) }

# per-state CONDITIONAL collected tax (tf=t_IR0 fixed; tau NOT present here)
condtax<-function(o){ TW<-(tau_soc+tIR0*0.9)*w1*o$h_w1_in_W
  TWW<-(tau_soc+tIR0*0.9)*(w1*o$h_w1_in_WW+w2*o$h_w2_in_WW)
  rWS<-ifelse(o$regime_model_WSE=="micro",rW_m,rW_r); TWSE<-(tau_soc+tIR0*0.9)*w1*o$h_w1_in_WSE + rWS*muYe*o$h_se_in_WSE
  rSE<-ifelse(o$regime_model_SE=="micro",rsE_m,rsE_r); TSE<-rSE*muYe*o$h_se_in_SE
  list(TW=TW,TWW=TWW,TWSE=TWSE,TSE=TSE,PW=o$P_W,PWW=o$P_WW,PWSE=o$P_WSE,PSE=o$P_SE,
       PU=pmax(1-o$P_W-o$P_WW-o$P_WSE-o$P_SE,0),
       tax=o$P_W*TW+o$P_WW*TWW+o$P_WSE*TWSE+o$P_SE*TSE) }

# decompose dTax = R0-R1 = sum ext*(tax0-tax1)/Rd into COMP (entry) + REVAL (same-state) per state
decomp<-function(c0,c1,lab){ st<-c("W","WW","WSE","SE"); P0<-list(c0$PW,c0$PWW,c0$PWSE,c0$PSE); P1<-list(c1$PW,c1$PWW,c1$PWSE,c1$PSE)
  Tt0<-list(c0$TW,c0$TWW,c0$TWSE,c0$TSE); Tt1<-list(c1$TW,c1$TWW,c1$TWSE,c1$TSE)
  say("\n--- %s : dTax decomposition (euros; dTax=R0-R1; negative => revenue RISES) ---",lab)
  compT<-0; revalT<-0
  for(k in 1:4){ comp<-sum(ex*(P0[[k]]-P1[[k]])*Tt0[[k]],na.rm=T)/Rd; reval<-sum(ex*P1[[k]]*(Tt0[[k]]-Tt1[[k]]),na.rm=T)/Rd
    compT<-compT+comp; revalT<-revalT+reval
    say("  %-4s : COMP(entry)=%+.4e  REVAL(same-state)=%+.4e", st[k],comp,reval) }
  dT<-sum(ex*(c0$tax-c1$tax),na.rm=T)/Rd
  say("  TOTAL: COMP=%+.4e  REVAL=%+.4e  sum=%+.4e  (direct dTax=%+.4e ; check=%.2e)",compT,revalT,compT+revalT,dT,abs(compT+revalT-dT))
  invisible(list(comp=compT,reval=revalT,dT=dT)) }

wq<-function(x,w,pr){ good<-is.finite(x)&is.finite(w)&w>0; if(sum(good)<2) return(rep(NA,length(pr))); x<-x[good];w<-w[good];o<-order(x);x<-x[o];w<-w[o];cw<-cumsum(w)/sum(w); approx(cw,x,pr,rule=2,ties="ordered")$y }
profile_induced<-function(o0,o1,lab){ dpSE<-(o1$P_SE+o1$P_WSE)-(o0$P_SE+o0$P_WSE); w<-ex*pmax(dpSE,0)
  N<-sum(ex*pmax(dpSE,0),na.rm=T)/Rd    # gross induced headcount-equiv
  Nnet<-sum(ex*dpSE,na.rm=T)/Rd
  turn<-muYe*o1$h_se_in_SE; q<-wq(turn,w,c(.25,.5,.75))
  taxper<-sum(w*(ifelse(o1$regime_model_SE=="micro",rsE_m,rsE_r)*turn),na.rm=T)/sum(w,na.rm=T)
  frac_micro<-sum(w*(o1$regime_model_SE=="micro"),na.rm=T)/sum(w,na.rm=T)
  sec<-sapply(1:3,function(s)sum(w*(acl==s),na.rm=T)/sum(w,na.rm=T))
  say("\n--- %s induced entrants ---",lab)
  say("  gross induced (ext-wt, /Rd)=%.0f ; NET induced=%.0f ; pop=%.0f",N,Nnet,pop)
  say("  induced-entrant turnover (euros/yr): Q1=%.0f  median=%.0f  Q3=%.0f",q[1],q[2],q[3])
  say("  mean collected tax per induced entrant (as SE)=%.0f eur ; frac choosing micro=%.2f",taxper,frac_micro)
  say("  sector mix of induced (retail/services/BNC)=%.2f / %.2f / %.2f",sec[1],sec[2],sec[3])
  invisible(list(N=N,turn=q,taxper=taxper,sec=sec,w=w,c1=c1)) }

say("solving baseline / M-reform / tau-subsidy (dtau=%.5f) at %.2fh ...",dtauB,el())
o0<-solve_o(p["tau"],FALSE); oA<-solve_o(p["tau"],TRUE); oB<-solve_o(p["tau"]+dtauB,FALSE)
c0<-condtax(o0); cA<-condtax(oA); cB<-condtax(oB)
say("pool: base SE+WSE=%.5f  M-reform=%.5f (dE=%+.5f)  subsidy=%.5f (dE=%+.5f)",
    sum(ex*(c0$PSE+c0$PWSE))/sum(ex), sum(ex*(cA$PSE+cA$PWSE))/sum(ex), sum(ex*((cA$PSE+cA$PWSE)-(c0$PSE+c0$PWSE)))/sum(ex),
    sum(ex*(cB$PSE+cB$PWSE))/sum(ex), sum(ex*((cB$PSE+cB$PWSE)-(c0$PSE+c0$PWSE)))/sum(ex))

# CHECK 2 (old): representative wage-side IR euro value -- confirm t_IR applied, not zero
grossW<-w1*o0$h_w1_in_W; irW<-tIR0*0.9*grossW; wm<-o0$P_W>0.05
say("\n=== wage-side IR sanity: IR_wage = t_IR*0.9*gross_wage, t_IR=%.2f ===",tIR0)
say("  among P_W>0.05 rows: median gross wage=%.0f  median IR piece=%.0f eur  (min>0? %s)",
    median(grossW[wm],na.rm=T),median(irW[wm],na.rm=T),all(irW[wm]>=0)&&median(irW[wm],na.rm=T)>0)

decomp(c0,cA,"ARM A (M-reform)")
decomp(c0,cB,"ARM B (tau-subsidy)")

# regime switching under the subsidy (reel -> micro) : collected-rate change
sw<-o0$regime_model_SE=="reel" & oB$regime_model_SE=="micro"
say("\n--- ARM B regime switching reel->micro among SE ---")
say("  ext-wt SE mass switching reel->micro (/Rd)=%.0f ; median rsE_r=%.3f rsE_m=%.3f (rate drop on switchers)",
    sum((ex*oB$P_SE)[sw],na.rm=T)/Rd, median(rsE_r[sw],na.rm=T), median(rsE_m[sw],na.rm=T))

pA<-profile_induced(o0,oA,"ARM A (M-reform)")
pB<-profile_induced(o0,oB,"ARM B (tau-subsidy)")
say("\n=== SIDE BY SIDE induced entrants ===")
say("  headcount:   A=%.0f   B=%.0f",pA$N,pB$N)
say("  median turnover:  A=%.0f   B=%.0f",pA$turn[2],pB$turn[2])
say("  tax/entrant:  A=%.0f   B=%.0f",pA$taxper,pB$taxper)
write_json(list(pA=pA[c("N","turn","taxper","sec")],pB=pB[c("N","turn","taxper","sec")]),file.path(SD,"diag_dTaxB.json"),auto_unbox=T,digits=4,pretty=T)
say("\n=== diag_dTaxB COMPLETE (%.2fh) ===",el())
