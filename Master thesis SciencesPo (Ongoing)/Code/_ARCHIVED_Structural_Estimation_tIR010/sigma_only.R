# sigma_only.R -- PART D of the stabilised fiscal exercise, standalone.
# sigma_cost band {0.05, 0.09} at the estimate node, t_IR=0.10. (0.07 == PART A.)
# Arm B tol 1e-6 (justified by PART A perturbation: dTax_B moves ~4% per 1e-5 in dtau,
# so 1e-6 pins dTax_B to <0.5%) + maxiter guard so uniroot cannot thrash.
# Marginal differencing; allocations solved at theta-hat, only revenue accounting varies.
SD<-"/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Structural_Estimation_tIR010"
suppressMessages(source(file.path(SD,"est_common.R"))); source(file.path(SD,"cost_dispersion.R")); source(file.path(SD,"chunked_solver.R"))
suppressMessages({library(jsonlite);library(dplyr)})
options(solver_ncores=4); NBATCH<-10; T0<-Sys.time(); Rd<-25
RPT<-c(); say<-function(...){l<-sprintf(...);cat(l,"\n");flush.console();RPT<<-c(RPT,l);writeLines(RPT,file.path(SD,"sigma_only_report.md"))}
el<-function()as.numeric(Sys.time()-T0,units="hours")
hb<-function(tag)write_json(list(tag=tag,elapsed_h=el()),file.path(SD,"Data/sig_heartbeat.json"),auto_unbox=T)
PN<-c("gamma_se","gamma_MH","phi","eta_w2","eta_se","S_L","S_H","tau","lambda_L","delta_sel")
j<-read_json(file.path(SD,"Data/theta_hat_full.json")); p<-sapply(PN,function(n)as.numeric(j$theta_hat[[n]]))
ca<-read_json(file.path(SD,"Data/calib_scalars_4state.json")); cb<-ca$calib
tIR0<-as.numeric(cb$t_IR); kap<-as.numeric(cb$kappa_reel); tau_soc<-as.numeric(cb$tau_soc); denom<-(1-kap)*(1-tIR0)
ext<-ext_sigma(0.90); s2y<-ext$sigma_y_sq; dSE<-p["delta_sel"]
ap<-read_json(file.path(SD,"Data/ability_params_v3.json")); vo<-as.numeric(ap$scalars$varrho)
gm<-function(l,k)setNames(sapply(l,function(e){v<-e[[k]];if(is.null(v))NA else v}),sapply(l,function(e)e$cell))
muW<-gm(ap$wage_primary,"mu");sigW<-sqrt(gm(ap$wage_primary,"sigma_sq"));muSE<-gm(ap$entrepreneurial,"mu");sigSE<-sqrt(gm(ap$entrepreneurial,"sigma_SE_sq"))
a_of<-function(cl) ifelse(cl==1,0.71,ifelse(cl==2,0.50,ifelse(cl==3,0.34,0.34)))
say("=== SIGMA-ONLY (PART D) === tol 1e-6, maxiter guard ; start %s",format(T0))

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
  a1<-1-a_of(acl); a1[!is.finite(a1)]<-0
  list(d=d,ex=ex,muYe=muYe,rsE_m=rsE_m,rsE_r=rsE_r,rW_m=rW_m,rW_r=rW_r,PRE=PRE,ratio=ratio,acl=acl,
       w1=PRE$w1,w2=PRE$w2,pop=sum(ex)/Rd,a1=a1)
}
solve_o<-function(SL,SH,tauv,flip,fr){ thl<-list(gamma=p[1],gamma_MH=p[2],phi=p[3],eta_w_2=p[4],eta_se=p[5],S_L=SL,S_H=SH,tau=tauv,delta_SE=p[10])
  PU<-fr$PRE; if(flip) PU$barM<-fr$PRE$barM*fr$ratio
  o<-rescaleP(solve_inner_chunked(thl,fr$d,ext,pre=PU,nbatch=NBATCH)$out, p[9]); hb(sprintf("solve tau=%.5f flip=%d at %.2fh",tauv,flip,el())); o }
tax_vec<-function(o,fr,tf){ dt<-tf-tIR0
  rsE_m<-pmax(fr$rsE_m+dt*fr$a1,0); rSE<-ifelse(o$regime_model_SE=="micro",rsE_m,fr$rsE_r)
  rW_m<-pmax(fr$rW_m+dt*fr$a1,0);   rWS<-ifelse(o$regime_model_WSE=="micro",rW_m,fr$rW_r)
  Tw_W <-tau_soc*fr$w1*o$h_w1_in_W  + tf*0.9*fr$w1*o$h_w1_in_W
  Tw_WW<-tau_soc*(fr$w1*o$h_w1_in_WW+fr$w2*o$h_w2_in_WW) + tf*0.9*(fr$w1*o$h_w1_in_WW+fr$w2*o$h_w2_in_WW)
  wage_WSE<-tau_soc*fr$w1*o$h_w1_in_WSE + tf*0.9*fr$w1*o$h_w1_in_WSE
  T_SE<-rSE*fr$muYe*o$h_se_in_SE; ent_WSE<-rWS*fr$muYe*o$h_se_in_WSE
  o$P_W*Tw_W+o$P_WW*Tw_WW+o$P_WSE*wage_WSE + o$P_WSE*ent_WSE+o$P_SE*T_SE }
dTax_marg<-function(o0,o1,fr,tf) sum(fr$ex*(tax_vec(o0,fr,tf)-tax_vec(o1,fr,tf)),na.rm=TRUE)/Rd
poolsum<-function(o,fr) (sum(fr$ex*o$P_SE,na.rm=TRUE)+sum(fr$ex*o$P_WSE,na.rm=TRUE))/sum(fr$ex)

node<-function(sc){ say("-- sigma_cost=%.2f : building frame at %.2fh --",sc,el()); fr<-make_frame(sc)
  o0<-solve_o(p["S_L"],p["S_H"],p["tau"],FALSE,fr); o1<-solve_o(p["S_L"],p["S_H"],p["tau"],TRUE,fr)
  dE<-poolsum(o1,fr)-poolsum(o0,fr); N<-dE*fr$pop; pool0<-poolsum(o0,fr)
  fB<-function(dt) poolsum(solve_o(p["S_L"],p["S_H"],p["tau"]+dt,FALSE,fr),fr)-pool0-dE
  lo<-0.002; hi<-0.030; if(fB(lo)*fB(hi)>0){hi<-0.20}
  rt<-uniroot(fB,c(lo,hi),tol=1e-6,maxiter=60); ob<-solve_o(p["S_L"],p["S_H"],p["tau"]+rt$root,FALSE,fr)
  dA<-dTax_marg(o0,o1,fr,tIR0); dB<-dTax_marg(o0,ob,fr,tIR0)
  say("sigma_cost=%.2f  dTax_A=%+.5e  dTax_B=%+.5e  dtau=%.6f  resid=%.1e  CPIE_A=%.1f  ratio=%.3f  (%.2fh)",
      sc,dA,dB,rt$root,poolsum(ob,fr)-pool0-dE,dA/N,(dA/N)/(dB/N),el())
  list(sc=sc,dTaxA=dA,dTaxB=dB,dtau=rt$root,CPIE_A=dA/N,ratio=(dA/N)/(dB/N)) }

res<-list("0.07"=list(sc=0.07,dTaxA=-1.489624e8,dTaxB=-1.067488e6,dtau=0.009772,CPIE_A=-19170.77,ratio=139.545))
for(sc in c(0.05,0.09)) res[[as.character(sc)]]<-node(sc)
say("\n=== SIGMA_COST BAND (stabilised, t_IR=0.10, estimate node) ===")
for(k in c("0.05","0.07","0.09")){x<-res[[k]]; say("sigma_cost=%s : dTax_A=%+.4e  dTax_B=%+.4e  ratio=%.3f",k,x$dTaxA,x$dTaxB,x$ratio)}
rr<-sapply(res,function(x)x$ratio); dbs<-sapply(res,function(x)x$dTaxB)
say("ratio range=[%.3f, %.3f] ; dTax_B all same sign=%s",min(rr),max(rr),all(dbs<0)||all(dbs>0))
write_json(res,file.path(SD,"sigma_only.json"),auto_unbox=TRUE,pretty=TRUE,digits=6)
say("=== SIGMA-ONLY COMPLETE (%.2fh) ===",el())
