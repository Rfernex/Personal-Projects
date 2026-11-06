# ======= Reduced-form targets for the validation ===================================
# For 8 occupation shares (W, WW, WSE, SE, U, SE_reel, SE_micro, WSE_micro) among
# all actives, 2015Q1 to 2019Q4, fits a 4-term ITS (trend, post dummy, post slope)
# and stores the fitted 2019Q4 share, its SE and the pre-reform mean share.
# validation_real.R compares the model to Delta = fitted 2019Q4 - pre-reform mean.
# Note: that Delta also contains the pre-reform trend, not only the reform effect.
# Output: Data/its_fitted_2019q4.csv
# ==============================================================================
# Project paths (set THESIS_CODE_ROOT or edit Code/paths.R)
if (!exists("CODE_ROOT")) source(file.path(Sys.getenv("THESIS_CODE_ROOT", "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis (Code)/Code"), "paths.R"))
EMP <- EMP_DIR
SD  <- STRUCT_DIR
suppressMessages({library(arrow);library(dplyr);library(lubridate);library(sandwich);library(jsonlite)})
ACTEU_FILTER <- c(1L, 2L)   # all actives (employed + unemployed)
script_dir <- EMP   # needed by its_helpers.R
source(file.path(EMP, "utils", "state_classifier_standalone.R"))
source(file.path(EMP, "utils", "its_helpers.R"))   # provides fit_indiv_lm
RPT<-c(); say<-function(...){l<-sprintf(...);cat(l,"\n");flush.console();RPT<<-c(RPT,l)}
STOPm<-function(m){say("\n[STOP] %s",m);writeLines(RPT,file.path(SD,"its_build_report.md"));quit(save="no",status=1)}
stopifnot(exists("fit_indiv_lm"))
say("Step 8.1 ITS targets build. Denominator: all-actives five-state base (acteu in {1,2}, age 15-64, AZ excluded, U included). Classification mirrors main.R verbatim.")

# Read the EEC for 2015-2019 and classify occupation states
pq <- EEC_PARQUET
if(!file.exists(pq)) STOPm(paste("EEC parquet missing:",pq))
need <- c("annee","trim","ident","noi","extri","acteu","age","nafg010n","nafg010pro2n",
          "stc","plract","autoent","autoenta","autoentb","autoentc","uneprof",
          "statuts2","statuts3","statuts4","nbtemp")
df <- open_dataset(pq, format="parquet") |> select(all_of(need)) |>
  filter(annee %in% 2015:2019) |> collect()
say("read %d EEC rows over 2015-2019 (raw, pre-filter)", nrow(df))
df <- df |> mutate(date = as.Date(paste0(annee,"-",(trim-1)*3+1,"-01")),
                   individual_id = paste0(ident,"_",noi))
df <- classify_occupation_state(df)

# Sample: actives aged 15-64, outside agriculture, quarter index t (1 = 2015Q1)
start_date<-as.Date("2015-01-01"); end_date<-as.Date("2019-10-01"); ref_date<-as.Date("2018-01-01")
base <- df |> filter(acteu %in% ACTEU_FILTER, date>=start_date, date<=end_date,
                     !is.na(age), age>=15, age<65, !(nafg010n %in% "AZ"), !(nafg010pro2n %in% "AZ"), !is.na(extri))
base <- base |> mutate(t = (year(date)-year(start_date))*4 + (quarter(date)-quarter(start_date)) + 1,
                       post = as.integer(date>=ref_date), P = pmax(0L, t - 13L + 1L))
say("all-actives base: %d person-quarter rows, %d quarters, %d unique individuals",
    nrow(base), n_distinct(base$t), n_distinct(base$individual_id))
if(n_distinct(base$t)!=20) STOPm(sprintf("expected 20 quarters, got %d", n_distinct(base$t)))

# One 0/1 indicator per series
OS<-base$occupation_state
ser<-list(
  W        = OS %in% "Wage only",
  WW       = OS %in% "Wage + Wage",
  WSE      = OS %in% c("Wage + Independent (régime réel)","Wage + Independent (régime micro)"),
  SE       = OS %in% c("Independent only (régime réel)","Independent only (régime micro)"),
  U        = OS %in% "Unemployed",
  SE_reel  = OS %in% "Independent only (régime réel)",
  SE_micro = OS %in% "Independent only (régime micro)",
  WSE_micro= OS %in% "Wage + Independent (régime micro)")
SERIES<-names(ser); say("eight series: %s", paste(SERIES,collapse=", "))

# Weighted share of each series by quarter, and check that the 5 states add up to ~1
qtot <- base |> group_by(t) |> summarise(tot=sum(extri), .groups="drop")
shares <- sapply(SERIES, function(s){ base$.y<-as.integer(ser[[s]])
  qs <- base |> group_by(t) |> summarise(num=sum(extri*.y), .groups="drop") |> left_join(qtot,by="t")
  setNames(qs$num/qs$tot, qs$t) })   # 20 x 8
shares <- shares[order(as.integer(rownames(shares))),]
say("\n20 x 8 quarterly weighted-share table (fractions):")
say(paste(c("t",SERIES),collapse="\t"))
for(i in 1:20) say(paste(c(i, sprintf("%.4f",shares[i,])),collapse="\t"))
addup <- rowSums(shares[,c("W","WW","WSE","SE","U")])
say("\nadding-up (W+WW+WSE+SE+U) per quarter: min=%.4f max=%.4f", min(addup), max(addup))
bad <- which(addup<0.97 | addup>1.0)
if(length(bad)) STOPm(sprintf("adding-up out of [0.97,1.0] at quarter(s) %s (values %s)", paste(bad,collapse=","), paste(sprintf("%.4f",addup[bad]),collapse=",")))
say("CHECKPOINT adding-up PASS (all quarters in [0.97,1.0]); residual=%.4f..%.4f unclassifiable", 1-max(addup),1-min(addup))

# ITS per series: weighted linear probability model on individual rows,
# SEs clustered by individual. L picks the fitted value at 2019Q4.
L <- c(1, 20, 1, 8)   # intercept, t = 20, post = 1, P = 8 at 2019Q4
res_rows<-list()
say("\nfitting four-term ITS per series (fit_indiv_lm, cluster=individual_id, HC1):")
for(s in SERIES){
  base$y <- as.integer(ser[[s]])
  fit <- fit_indiv_lm(y ~ t + post + P, data=base, weights_col="extri", cluster_col="individual_id")
  if(is.null(fit)) STOPm(sprintf("fit_indiv_lm returned NULL for series %s", s))
  cf <- coef(fit$model)   # intercept, t, post, P
  V1 <- sandwich::vcovCL(fit$model, cluster=base$individual_id, type="HC1")
  fitted20 <- sum(cf * L)
  se20 <- sqrt(as.numeric(t(L) %*% V1 %*% L))
  pre_mean <- with(base, sum(extri*y*(t<=12))/sum(extri*(t<=12)))   # pre-reform mean share (t <= 12)
  # Same fit on the 20 quarterly shares must give the same fitted value
  agg <- data.frame(share=shares[,s], t=1:20, post=as.integer((1:20)>=13), P=pmax(0L,(1:20)-12L), w=qtot$tot[order(qtot$t)])
  acf <- coef(lm(share ~ t + post + P, data=agg, weights=w))
  fitted20_agg <- sum(acf * L)
  if(abs(fitted20 - fitted20_agg) > 1e-6) STOPm(sprintf("cross-check FAIL for %s: indiv fitted %.6f != aggregate fitted %.6f", s, fitted20, fitted20_agg))
  r2 <- summary(fit$model)$r.squared
  res_rows[[s]] <- data.frame(state=s, fitted_share_2019q4=fitted20, se_fitted_2019q4=se20,
                              pre_reform_mean_share=pre_mean, n_quarters=20L, r2=r2,
                              hac_L="HC1 clustered on individual_id", stringsAsFactors=FALSE)
  say("  %-9s fitted2019Q4=%.4f (delta SE %.4f) pre_mean=%.4f  xcheck|d|=%.2e  Delta_s=%+.4f",
      s, fitted20, se20, pre_mean, abs(fitted20-fitted20_agg), fitted20-pre_mean)
}
out <- do.call(rbind, res_rows)

# Residual check on the 20-point fits
say("\nresidual diagnostic (aggregate 4-term fit, 20 points): max|resid| vs 2*resid-SD per series:")
resid_flag<-c()
for(s in SERIES){
  agg <- data.frame(share=shares[,s], t=1:20, post=as.integer((1:20)>=13), P=pmax(0L,(1:20)-12L), w=qtot$tot[order(qtot$t)])
  m<-lm(share ~ t + post + P, data=agg, weights=w); r<-residuals(m); rsd<-sd(r)
  flag <- max(abs(r)) > 2*rsd; if(flag) resid_flag<-c(resid_flag,s)
  say("  %-9s max|resid|=%.4f  2*SD=%.4f  %s", s, max(abs(r)), 2*rsd, ifelse(flag,"FLAG (outside band)","ok"))
}

# Save
write.csv(out, file.path(SD,"Data","its_fitted_2019q4.csv"), row.names=FALSE)
say("\nobserved_Delta_s (fitted2019Q4 - pre_reform_mean), sign expectation SE/SE_micro/WSE/WSE_micro POSITIVE:")
for(s in SERIES) say("  %-9s Delta_s=%+.4f", s, out$fitted_share_2019q4[out$state==s]-out$pre_reform_mean_share[out$state==s])
say("\nresidual-band flags: %s", ifelse(length(resid_flag),paste(resid_flag,collapse=","),"none"))
say("OUTPUT written: %s", file.path(SD,"Data","its_fitted_2019q4.csv"))
writeLines(RPT, file.path(SD,"its_build_report.md"))
cat("\n=== ITS TARGETS BUILD COMPLETE ===\n")
