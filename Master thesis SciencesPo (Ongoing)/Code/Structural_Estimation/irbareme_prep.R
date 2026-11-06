# =============================================================================
# irbareme_prep.R -- DETERMINISTIC PREP ONLY (no production files touched).
# (1) implement + self-test ir_bareme_2018 (revenus-2018, one part).
# (2) confirm micro-social rates and reel base.
# (3) compute B_rep and t_bar_IR from the pre-reform micro entrepreneurs.
# (4) report old (0.15) vs new (t_bar_IR) rho_m, rho_r at the sector means.
# =============================================================================
SD<-"/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Structural_Estimation"
suppressMessages({library(arrow);library(dplyr);library(jsonlite)})

# ---- STEP 1: barème (vectorised marginal-bracket) + STEP 4 decote hook (DISABLED) ----
ir_bareme_2018 <- function(base){
  lb <- c(0, 9964, 27519, 73779, 156244)      # segment lower bounds
  ub <- c(9964, 27519, 73779, 156244, Inf)    # segment upper bounds
  rt <- c(0, 0.14, 0.30, 0.41, 0.45)          # marginal rates
  base <- pmax(as.numeric(base), 0)
  tax <- numeric(length(base))
  for(i in seq_along(lb)) tax <- tax + rt[i]*pmax(pmin(base, ub[i]) - lb[i], 0)
  ## STEP 4 -- decote hook (DISABLED). To enable later, uncomment:
  ##   tax <- ir_decote_2018(tax, base)   # low-income rebate; slots HERE, after gross IR
  tax
}
cat("=== STEP 1: barème self-tests (to the euro) ===\n")
for(x in c(45000,13500,90000)) cat(sprintf("  ir_bareme_2018(%d) = %.2f  (round %d)\n", x, ir_bareme_2018(x), round(ir_bareme_2018(x))))
stopifnot(round(ir_bareme_2018(45000))==7702, round(ir_bareme_2018(13500))==495, round(ir_bareme_2018(90000))==22986)
cat("  ALL THREE TESTS PASS.\n")
cat("  vectorised check ir_bareme_2018(c(45000,13500,90000)) = ", paste(round(ir_bareme_2018(c(45000,13500,90000))),collapse=", "),"\n")

# ---- confirmations ----
ca<-read_json(file.path(SD,"Data/calib_scalars_4state.json"))$calib
kmap<-unlist(ca$kappa_micro_map); amap<-unlist(ca$abatement_rate_map)
cat("\n=== CONFIRM micro-social rates (kappa_micro_map, 2018) ===\n"); print(kmap)
cat("=== CONFIRM abatements a_s (abatement_rate_map) ===\n"); print(amap)
cat(sprintf("=== CONFIRM kappa_reel = %.3f ; stored t_IR = %.3f ===\n", as.numeric(ca$kappa_reel), as.numeric(ca$t_IR)))
cat("Reel IR base = (1-kappa_r)(1-c)*turnover  [profit NET of contributions], consistent with rho_r=(1-c)(1-kappa_r)(1-t): CONFIRMED by construction.\n")

# ---- STEP 2: B_rep and t_bar_IR from pre-reform micro entrepreneurs ----
pan<-read_parquet(file.path(SD,"Data/panel_step2_v6.parquet"))
need<-c("model_state","regime_sub","revent_cont","abatement_class","extri","individual_id")
miss<-need[!need%in%names(pan)]; if(length(miss)) stop("panel missing: ",paste(miss,collapse=","))
a_of<-function(cl) ifelse(cl==1,0.71,ifelse(cl==2,0.50,ifelse(cl==3,0.34,NA_real_)))
mic<-pan|>filter(model_state=="SE", regime_sub=="micro", is.finite(revent_cont), revent_cont>0,
                 abatement_class%in%c(1,2,3), is.finite(extri), extri>0)|>
  distinct(individual_id,.keep_all=TRUE)|>
  mutate(a_s=a_of(abatement_class), abated=(1-a_s)*revent_cont)
wmed<-function(x,w){o<-order(x);x<-x[o];w<-w[o];cw<-cumsum(w)/sum(w);x[which(cw>=0.5)[1]]}
B_rep<-wmed(mic$abated, mic$extri); B_rep_unw<-median(mic$abated)
t_bar_IR<-ir_bareme_2018(B_rep)/B_rep
cat(sprintf("\n=== STEP 2: representative constant rate ===\n"))
cat(sprintf("  pre-reform micro entrepreneurs (distinct): %d\n", nrow(mic)))
cat(sprintf("  turnover measure: revent_cont (bracket geometric midpoint, annual euros); median abated (1-a)*turnover:\n"))
cat(sprintf("  B_rep (extri-weighted median of (1-a)*turnover) = %.1f euros ; unweighted = %.1f\n", B_rep, B_rep_unw))
cat(sprintf("  t_bar_IR = ir_bareme_2018(B_rep)/B_rep = %.2f / %.1f = %.5f  (old constant was 0.15)\n", ir_bareme_2018(B_rep), B_rep, t_bar_IR))

# ---- old-vs-new rho at sector means (structural; barème NEVER enters rho) ----
sec<-data.frame(sector=c("retail-BIC","services-BIC","BNC"), class=c(1,2,3),
                cbar=c(0.76,0.60,0.54), a_s=c(0.71,0.50,0.34), kappa_m=c(kmap["1"],kmap["2"],kmap["3"]))
kr<-as.numeric(ca$kappa_reel)
rho_m_f<-function(t,c,k,a) 1 - c - (k + t*(1-a))
rho_r_f<-function(t,c)     (1 - c)*(1 - kr)*(1 - t)
cat("\n=== old (t=0.15) vs new (t=t_bar_IR) rho at sector means ===\n")
cat(sprintf("%-14s %8s %8s %8s | %10s %10s | %10s %10s\n","sector","cbar","a_s","kappa_m","rho_m_old","rho_m_new","rho_r_old","rho_r_new"))
for(i in 1:3){ s<-sec[i,]
  cat(sprintf("%-14s %8.2f %8.2f %8.3f | %10.4f %10.4f | %10.4f %10.4f\n", s$sector,s$cbar,s$a_s,s$kappa_m,
    rho_m_f(0.15,s$cbar,s$kappa_m,s$a_s), rho_m_f(t_bar_IR,s$cbar,s$kappa_m,s$a_s),
    rho_r_f(0.15,s$cbar), rho_r_f(t_bar_IR,s$cbar))) }

# ---- annualisation sanity: are the model bases annual euros? ----
cat("\n=== annualisation sanity (bases must be ANNUAL euros for the barème) ===\n")
se_turn<-pan|>filter(model_state=="SE",is.finite(revent_cont))|>distinct(individual_id,.keep_all=T)
cat(sprintf("  observed SE turnover (revent_cont) median = %.0f euros/yr (should be ~1e4-1e5): %s\n",
    median(se_turn$revent_cont,na.rm=T), ifelse(median(se_turn$revent_cont,na.rm=T)>5000,"ANNUAL, OK","SUSPECT")))
if("w_1"%in%names(pan)&&"h_pri_ann_mean"%in%names(pan)){ w5<-pan|>filter(model_state=="W",w_1>0,h_pri_ann_mean>0)|>distinct(individual_id,.keep_all=T)|>mutate(gw=w_1*h_pri_ann_mean)
  cat(sprintf("  gross wage w_1*h_pri median = %.0f euros/yr (should be ~1e4-5e4): %s\n", median(w5$gw,na.rm=T), ifelse(median(w5$gw,na.rm=T)>5000,"ANNUAL, OK","SUSPECT"))) }
cat("\n=== prep done (no production files touched) ===\n")
