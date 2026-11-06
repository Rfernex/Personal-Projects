# ==== Structural Estimation — Step 2 patch: rho imputation (SE & WSE) =========
# Replaces the single rho_m_i / rho_r_i with FOUR counterfactual income-share
# columns + an imputation-source tag, so Step 6 can evaluate V^SE (primary-
# sector returns) and V^WSE (secondary-sector returns) for EVERY worker:
#   rho_m_SE_i,  rho_r_SE_i   -> V^SE  (solo entrepreneurship, primary sector)
#   rho_m_WSE_i, rho_r_WSE_i  -> V^WSE (hybrid, secondary sector; = SE except WSE)
#   rho_imputation_source
#
# Sector affiliation: SE / W / WW / U use the PRIMARY sector (nafg010n);
# WSE uses the SECONDARY sector (nafg010pro2n). 5-tier imputation for workers
# without a usable own sector (chiefly the unemployed). Reads & overwrites
# panel_step2_v2.parquet (the pipeline panel; = "v5" in the spec's numbering).
#
# INPUT NOTE: spec names panel_step2_v4/v5; the actual pipeline file is
# panel_step2_v2.parquet (kept for downstream consistency).
# =============================================================================

cat("========================================\nStep 2 patch: rho imputation (SE & WSE)\n========================================\n\n")
if (!require("pacman")) install.packages("pacman")
pacman::p_load(arrow, dplyr, jsonlite)

data_dir <- "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Code/Structural_Estimation_tIR010/Data"
parquet_path <- "/Users/rfernex/Documents/Education/SciencesPo/Courses/M2/Master thesis/Empirical Analysis/Data (CONFIDENTIAL)/EEmploi_2002_2013/eec2010_2024.parquet"
panel <- arrow::read_parquet(file.path(data_dir, "panel_step2_v6.parquet"))   # PATCH 2: 4-state
calib <- jsonlite::read_json(file.path(data_dir, "calib_scalars_4state.json"))$calib
t_IR <- as.numeric(calib$t_IR); kappa_reel <- as.numeric(calib$kappa_reel)

req <- c("individual_id","date","model_state","cell","extri",
         "nafg010n","nafg010pro2n","soc_con_class_main","soc_con_class_sec",
         "abatement_class_main","abatement_class_sec","cost_sector_main","cost_sector_sec")
miss <- setdiff(req, names(panel))
if (length(miss) > 0) stop("Step 2 patch halted — missing column(s): ", paste(miss, collapse=", "))

# nafg021 (for GI G/H/I refinement) — dropped from panel_step2_v2; re-join.
naf21 <- open_dataset(parquet_path) |>
  select(ident, noi, annee, trim, nafg021n, nafg021pro2n) |> collect() |>
  mutate(individual_id = paste0(ident, "_", noi),
         date = as.Date(paste0(annee, "-", (trim - 1) * 3 + 1, "-01"))) |>
  select(individual_id, date, nafg021n, nafg021pro2n)
panel <- panel |> left_join(naf21, by = c("individual_id", "date"))

# ── Sector -> (a_s, kappa, cost) with GI dominant-activity refinement ───────────
abate_map <- c(`1`=0.71, `2`=0.50, `3`=0.34, `99`=NA_real_)
kappa_map <- c(`1`=0.128, `2`=0.220, `3`=0.222, `4`=0.220, `99`=NA_real_)
abate_lk <- function(code) unname(abate_map[as.character(code)])
kappa_lk <- function(code) unname(kappa_map[as.character(code)])
gi_a_s  <- function(naf,n21,ab) ifelse(!is.na(naf)&naf=="GI",
             ifelse(n21=="G",0.71, ifelse(n21 %in% c("H","I"),0.50,0.71)), abate_lk(ab))
gi_kap  <- function(naf,n21,sc) ifelse(!is.na(naf)&naf=="GI",
             ifelse(n21=="G",0.128, ifelse(n21 %in% c("H","I"),0.220,0.128)), kappa_lk(sc))
gi_cost <- function(naf,n21,co) ifelse(!is.na(naf)&naf=="GI",
             ifelse(n21=="G",0.843, ifelse(n21=="H",0.65, ifelse(n21=="I",0.60,0.843))), co)
rho_m_f <- function(a,k,c) 1 - c - (k + t_IR*(1 - a))
rho_r_f <- function(c)     (1 - c) * (1 - kappa_reel) * (1 - t_IR)

# ── Per-row routed shares (primary 'M' and secondary 'S') ───────────────────────
panel <- panel |>
  mutate(asM=gi_a_s(nafg010n,nafg021n,abatement_class_main),
         kpM=gi_kap(nafg010n,nafg021n,soc_con_class_main),
         csM=gi_cost(nafg010n,nafg021n,cost_sector_main),
         validM = is.finite(asM)&is.finite(kpM)&is.finite(csM),
         rho_m_M=rho_m_f(asM,kpM,csM), rho_r_M=rho_r_f(csM),
         asS=gi_a_s(nafg010pro2n,nafg021pro2n,abatement_class_sec),
         kpS=gi_kap(nafg010pro2n,nafg021pro2n,soc_con_class_sec),
         csS=gi_cost(nafg010pro2n,nafg021pro2n,cost_sector_sec),
         validS = is.finite(asS)&is.finite(kpS)&is.finite(csS),
         rho_m_S=rho_m_f(asS,kpS,csS), rho_r_S=rho_r_f(csS))

# ── Per-worker OWN sector rho (modal valid wave) ────────────────────────────────
# primary: modal valid-primary (rho_m_M,rho_r_M); covers own_sector_data (non-U)
# and own_sector_history (U with an employed spell).
prim <- panel |> filter(validM) |> count(individual_id, rho_m_M, rho_r_M, name="nw") |>
  group_by(individual_id) |> slice_max(nw, n=1, with_ties=FALSE) |> ungroup() |>
  transmute(individual_id, rho_m_SE_own=rho_m_M, rho_r_SE_own=rho_r_M)
sec  <- panel |> filter(validS) |> count(individual_id, rho_m_S, rho_r_S, name="nw") |>
  group_by(individual_id) |> slice_max(nw, n=1, with_ties=FALSE) |> ungroup() |>
  transmute(individual_id, rho_m_WSE_own=rho_m_S, rho_r_WSE_own=rho_r_S)

wk <- panel |> group_by(individual_id) |> arrange(date, .by_group=TRUE) |>
  summarise(model_state=as.character(first(model_state)), cell=as.character(first(cell)),
            extri=first(extri), soc_sec_present=any(!is.na(soc_con_class_sec)),
            soc_main_first=first(soc_con_class_main[validM]), .groups="drop") |>
  left_join(prim, by="individual_id") |> left_join(sec, by="individual_id") |>
  mutate(own = !is.na(rho_m_SE_own))

# ── Cell-mean / population-mean tiers (over workers with own primary rho) ────────
own <- wk |> filter(own)
cell_sewse <- own |> filter(model_state %in% c("SE","WSE")) |> group_by(cell) |>
  summarise(n_sewse=n(), m_sewse=weighted.mean(rho_m_SE_own,extri),
            r_sewse=weighted.mean(rho_r_SE_own,extri), .groups="drop")
cell_all <- own |> group_by(cell) |>
  summarise(n_all=n(), m_all=weighted.mean(rho_m_SE_own,extri),
            r_all=weighted.mean(rho_r_SE_own,extri), .groups="drop")
pop_m <- weighted.mean(own$rho_m_SE_own, own$extri); pop_r <- weighted.mean(own$rho_r_SE_own, own$extri)

wk <- wk |> left_join(cell_sewse, by="cell") |> left_join(cell_all, by="cell") |>
  mutate(
    # PATCH 2: U workers removed from the sample, so the U-specific
    # "own_sector_history" tier is gone. Active workers without a usable own
    # sector fall back to cell means then the population mean (no-NA guarantee).
    rho_imputation_source = dplyr::case_when(
      own                                             ~ "own_sector_data",
      !own & !is.na(n_sewse) & n_sewse >= 5           ~ "cell_mean_se_wse",
      !own & !is.na(n_all)   & n_all   >= 5           ~ "cell_mean_all_sectored",
      TRUE                                            ~ "population_mean"),
    rho_m_SE_i = dplyr::case_when(own ~ rho_m_SE_own,
      rho_imputation_source=="cell_mean_se_wse"       ~ m_sewse,
      rho_imputation_source=="cell_mean_all_sectored" ~ m_all,
      TRUE                                            ~ pop_m),
    rho_r_SE_i = dplyr::case_when(own ~ rho_r_SE_own,
      rho_imputation_source=="cell_mean_se_wse"       ~ r_sewse,
      rho_imputation_source=="cell_mean_all_sectored" ~ r_all,
      TRUE                                            ~ pop_r),
    # Secondary sector differs only for WSE workers with an observed sec sector.
    rho_m_WSE_i = if_else(model_state=="WSE" & !is.na(rho_m_WSE_own), rho_m_WSE_own, rho_m_SE_i),
    rho_r_WSE_i = if_else(model_state=="WSE" & !is.na(rho_r_WSE_own), rho_r_WSE_own, rho_r_SE_i))

# ── Attach to panel (broadcast), drop deprecated single rho + transient cols ────
panel_out <- panel |>
  select(-any_of(c("rho_m_i","rho_r_i",
                   "rho_m_SE_i","rho_r_SE_i","rho_m_WSE_i","rho_r_WSE_i","rho_imputation_source")),
         -nafg021n, -nafg021pro2n, -asM,-kpM,-csM,-validM,-rho_m_M,-rho_r_M,
         -asS,-kpS,-csS,-validS,-rho_m_S,-rho_r_S) |>
  left_join(wk |> select(individual_id, rho_m_SE_i, rho_r_SE_i, rho_m_WSE_i, rho_r_WSE_i,
                         rho_imputation_source), by="individual_id")

# =============================================================================
# DIAGNOSTICS
# =============================================================================
cat("[D1] Workers by rho_imputation_source:\n")
print(wk |> count(rho_imputation_source) |> as.data.frame())

ssum <- function(x){ x<-x[!is.na(x)]
  c(mean=mean(x),sd=sd(x),min=min(x),max=max(x),p10=quantile(x,.1),p25=quantile(x,.25),
    p50=quantile(x,.5),p75=quantile(x,.75),p90=quantile(x,.9)) }
cat("\n[D2] rho_m_SE_i / rho_r_SE_i by model_state:\n")
for (st in c("W","WW","WSE","SE")) { s<-wk|>filter(model_state==st); if(!nrow(s))next
  cat(sprintf("  %s (n=%s):\n", st, format(nrow(s),big.mark=",")))
  print(round(rbind(rho_m_SE=ssum(s$rho_m_SE_i), rho_r_SE=ssum(s$rho_r_SE_i)),4)) }
cat("\n[D3] rho_m_WSE_i / rho_r_WSE_i by model_state:\n")
for (st in c("W","WW","WSE","SE")) { s<-wk|>filter(model_state==st); if(!nrow(s))next
  cat(sprintf("  %s (n=%s):\n", st, format(nrow(s),big.mark=",")))
  print(round(rbind(rho_m_WSE=ssum(s$rho_m_WSE_i), rho_r_WSE=ssum(s$rho_r_WSE_i)),4)) }

cat("\n[D4] Cell-level (cell, SE+WSE_count, rho_m_SE_cell_mean, rho_r_SE_cell_mean):\n")
print(as.data.frame(cell_sewse |> transmute(cell, SE_WSE_count=n_sewse,
      rho_m_SE_cell_mean=round(m_sewse,4), rho_r_SE_cell_mean=round(r_sewse,4))), row.names=FALSE)

cat("\n[D5] Example workers across source tiers:\n")
set.seed(1)
ex <- wk |> group_by(rho_imputation_source) |> slice_sample(n=1) |> ungroup()
print(as.data.frame(ex |> transmute(individual_id, model_state,
      rho_m_SE_i=round(rho_m_SE_i,4), rho_r_SE_i=round(rho_r_SE_i,4),
      rho_m_WSE_i=round(rho_m_WSE_i,4), rho_r_WSE_i=round(rho_r_WSE_i,4),
      rho_imputation_source)), row.names=FALSE)

wse <- wk |> filter(model_state=="WSE", !is.na(rho_m_WSE_own))
cat(sprintf("\n[D6] WSE workers with own secondary sector: %d ; of which rho_m_SE != rho_m_WSE: %d\n",
            nrow(wse), sum(abs(wse$rho_m_SE_i - wse$rho_m_WSE_i) > 1e-9)))
if (nrow(wse)) print(round(summary(wse$rho_m_SE_i - wse$rho_m_WSE_i), 4))

# =============================================================================
# CHECKPOINTS
# =============================================================================
fails <- character(0)
cols4 <- c("rho_m_SE_i","rho_r_SE_i","rho_m_WSE_i","rho_r_WSE_i")
if (any(sapply(cols4, function(c) any(is.na(wk[[c]]))))) fails<-c(fails,"(a) NA in a rho column")
if (any(wk$rho_m_SE_i <= -0.10) || any(wk$rho_m_WSE_i <= -0.10)) fails<-c(fails,"(b) rho_m <= -0.10")
if (any(wk$rho_r_SE_i<=0|wk$rho_r_SE_i>=1) || any(wk$rho_r_WSE_i<=0|wk$rho_r_WSE_i>=1)) fails<-c(fails,"(c) rho_r outside (0,1)")
if (any(is.na(wk$rho_imputation_source))) fails<-c(fails,"(d) NA imputation source")
# (e) WSE-with-sec rho_m_WSE re-derived from soc_con_class_sec matches
chk_e <- wk |> filter(model_state=="WSE", !is.na(rho_m_WSE_own)) |>
  mutate(ok = abs(rho_m_WSE_i - rho_m_WSE_own) < 1e-9)
if (any(!chk_e$ok)) fails<-c(fails,"(e) WSE rho_m not from secondary sector")

if (length(fails)>0) { cat("\n[HALT] checkpoint failures:\n  ",paste(fails,collapse="\n  "),"\n")
  stop("Step 2 patch checkpoints failed: ", paste(fails, collapse="; ")) }
cat("\n[CHK] (a) no NA  (b) rho_m>-0.10  (c) rho_r in (0,1)  (d) source set  (e) WSE sec-derived  ALL PASS\n")

arrow::write_parquet(panel_out, file.path(data_dir, "panel_step2_v6.parquet"))
cat("\n[SAVE] panel_step2_v6.parquet rewritten with rho_m_SE_i/rho_r_SE_i/rho_m_WSE_i/rho_r_WSE_i + source.\n")
cat("========================================\nStep 2 patch complete.\n========================================\n")
