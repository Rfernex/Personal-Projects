# Replication package: Self-Employment and Dual-Jobholding in France after the 2018 Micro-Entrepreneur Reform

Romain Fernex, Master in Economics, Sciences Po (May 2026). Supervisor: Pierre Cahuc.

This package reproduces every table, figure and number of the master thesis "Self-Employment and Dual-Jobholding: Compositional Shifts in the French Labour Market in Response to the 2018 Microentrepreneurship Reform".

The thesis has two parts, and so does the code:

1. **Reduced form** (`Code/Empirical_Analysis`). Descriptive statistics and interrupted time series (ITS) on the French Labour Force Survey (Enquête Emploi en Continu, EEC), 2015 to 2019. Question: did the 2018 doubling of the micro-entrepreneur turnover ceiling change the share of solo and hybrid micro-entrepreneurs?
2. **Structural model** (`Code/Structural_Estimation`). A static model of occupational choice between wage work (W), two wage jobs (WW), a wage job plus a business (WSE) and a business only (SE), with a choice between the micro and the standard (réel) tax regime. Ten preference parameters are estimated by GMM on pre-reform data, the model is validated on the real reform, and it is used to compare the ceiling reform with a flat tax subsidy.

Companion documents in `docs/`:

| File | What it is |
|---|---|
| `docs/thesis_explained.pdf` | Long explanation of the code and of the structural estimation, with worked examples |
| `docs/pipeline_explorer.html` | Interactive map of the pipeline, with a tab on the GMM |
| `docs/code_review.md` | Known weaknesses of the code and design, with fixes and expected impact |
| `docs/PIPELINE.html` | Fix explorer: switch each fix of the code review on and off and see which scripts change, which must be re-run, which results move, and how long it takes |
| `docs/DESIGN_PLAN.html` | Study design: the question, data, identification, model, estimation, validation and counterfactual, with every choice, its cost, the shortcomings and the open decisions |

---

## 1. Data

The EEC microdata are confidential and are not included. They can be requested from the French Research Data Network (Réseau Quetelet / ADISP) or used through the CASD secure environment.

| File | Content | Where to put it |
|---|---|---|
| `eec2010_2024.dta` | EEC quarterly files 2010Q1 to 2024Q4, stacked (individual level) | `Data (CONFIDENTIAL)/EEmploi_2002_2013/` |
| `qc2016.dta`, `qc2017.dta` | EEC complementary questionnaires 2016 and 2017 (used for the diploma variable `dip`, which is missing in the main files for those years) | same folder |

Convert them once to parquet (much faster to read):

```bash
Rscript Code/Empirical_Analysis/utils/convert_to_parquet.R
```

```bash
Rscript Code/Empirical_Analysis/utils/convert_qc_to_parquet.R
```

External calibration sources (all public, values are hard-coded in the scripts and listed in Appendix H of the thesis): URSSAF micro-entrepreneur contribution rates 2018, CGI articles 50-0 and 102 ter (abatements), INSEE Esane 2023 value-added rates by sector (operating-cost ratios), Chetty (2012) Hicksian labour supply elasticity, Bhandari et al. (2024) self-employed income volatility ratio.

---

## 2. Software

Tested with R 4.5.1 on macOS (Apple silicon, 16 GB of memory, 4 to 6 cores).

Main packages and versions: arrow 21.0.0, dplyr 1.1.4, tidyr 1.3.1, ggplot2 3.5.2, sandwich 3.1.1, lmtest 0.9.40, statmod 1.5.0, randtoolbox 2.0.5, jsonlite 2.0.0, survey 4.4.8, modelsummary 2.6.0, kableExtra 1.4.0, marginaleffects 0.32.0, patchwork 1.3.2, lubridate 1.9.4, haven 2.5.5, MASS 7.3.65. Scripts install missing packages through `pacman`.

LaTeX tables are compiled with `pdflatex` (TeX Live or MacTeX).

The structural scripts fork processes with `parallel::mclapply`, which works on macOS and Linux but not on Windows (they fall back to one core there, which is much slower).

---

## 3. Setup

All folders are defined once, in `Code/paths.R`. On a new machine, set one environment variable to the `Code` folder:

```bash
export THESIS_CODE_ROOT="/path/to/Empirical Analysis (Code)/Code"
```

Every script sources `paths.R` through this variable, so you can run any script from any working directory.

---

## 4. How to run everything

### 4.1 Reduced form (about 1 hour)

```bash
Rscript Code/Empirical_Analysis/main.R
```

This builds the analysis data frame `df_arrow` (classification of every respondent, sector classes, gross wages) and runs all the scripts listed in `all_scripts`, twice: once with employed people as the denominator (`On_Working_Actives`, used in the thesis) and once with employed plus unemployed (`On_All_Actives`). Outputs go to `Code/Empirical_Analysis/Output/<variant>/`.

Two figures of the thesis come from scripts that `main.R` does not run. Run them after `main.R` in the same R session (they need `df_arrow`, `ACTEU_FILTER` and `output_dir`):

```r
source(file.path(EMP_DIR, "Transition Analyses", "micro_only_inflows.R"))
source(file.path(EMP_DIR, "Transition Analyses", "wage_entrepreneur_inflows.R"))
```

### 4.2 Structural model (roughly a day of computing in total)

Run the steps in this order. Each one reads the output of the previous ones from `Code/Structural_Estimation/Data/`.

| Order | Script | What it does | Main output | Approx. time |
|---|---|---|---|---|
| 1 | `main.R` | Builds df_arrow, then Steps 0 to 5 below | | under 1 h |
| 1a | `step0_build_panel.R` | Pre-reform panel, one modal state per worker, hours, wages, hours bounds | `panel_pre_4state.parquet` | |
| 1b | `step1_2_modal_shares_v2.R` | Sector routing, calibration scalars | `calib_scalars_4state.json` | |
| 1c | `step2_rho_imputation.R` | Net income shares rho for every worker | `panel_step2_v6.parquet` | |
| 1d | `step3_ability_params.R` | Lognormal ability distributions by cell | `ability_params.json` | |
| 1e | `step4_eta_w_calibration.R` | eta_w_1 from Chetty (2012) | `eta_w_v2.json` | |
| 1f | `step5_draws.R` | 25 ability draws per worker | `draws_4state_v2.parquet` | |
| 2 | `step3_heckman_w2.R` | Selection correction for the second-job wage. **Must run before Step 5**, so run it after 1d and re-run 1f | `ability_params_v3.json` | minutes |
| 3 | `step12_lever1_logitscale.R`, then `lever2`, `lever3`, `lever5` | Quick GMM on a 2,000-worker subsample, used as the starting point of the full GMM | `evolution_results.rds` (stage 5) | not logged |
| 4 | `estimation_full.R` | Full-sample two-step GMM | `checkpoint_full.json` | 4 h |
| 5 | `recover_full_se.R` | Moment fit, standard errors and J at the saved estimate | `theta_hat_full.json` | 45 min |
| 6 | `build_its_targets.R` | Reduced-form targets for the validation | `its_fitted_2019q4.csv` | minutes |
| 7 | `validation_real.R` | Doubles the ceiling, compares with the ITS | `validation_real_report.md` | 25 min |
| 8 | `counterfactual.R` | Ceiling reform vs matched tau subsidy, with robustness | `counterfactual_report.md` | several hours |
| 9 | `counterfactual_regime.R` | Split of the counterfactual by regime and state | `counterfactual_regime_report.md` | under 1 h |
| 10 | `sigma_cost_sweep.R` | Counterfactual ratio for sigma_cost = 0.05 and 0.09 | `sigma_cost_sweep_report.md` | a few hours |
| 11 | `diag_interval.R` | Check of the bracket-midpoint assumption | `diag_interval.md` | under 1 h |

Practical order: run `main.R` (steps 0 to 5), then `step3_heckman_w2.R`, then `step5_draws.R` again so that the draws use the corrected second-job wage, then items 3 to 11.

`lever4` and `lever6` are side branches (an unemployment state, a measurement-error variant). They are not needed for the final estimate.

Every script that solves the model sources `est_common.R` (data, moments, logit helpers), `step6_inner_solver.R` (the model), `cost_dispersion.R` and `chunked_solver.R`.

### 4.3 Reproducibility

- All random numbers come from fixed seeds: 20260514 for draws, bootstraps and cost dispersion, 20240101 in Step 3.
- The 25 ability draws per worker are built once and reused at every parameter value (common random numbers). This makes the GMM objective smooth and makes the validation and the counterfactual compare like with like.
- Re-running Step 3 on the current input reproduces `ability_params.json` exactly (all 553 numeric fields checked in October 2026).
- The full GMM is a local search started from the lever stage-5 estimate, so it can land on a slightly different point if the starting value changes.

---

## 5. Where each result comes from

Paths are relative to `Code/Empirical_Analysis/Output/On_Working_Actives/` for the reduced form and to `Code/Structural_Estimation/` for the model.

### Reduced form

| Thesis | Script |
|---|---|
| Table 2 (categories) | `main.R` (category counts printed to the console) |
| Tables 1 and 3 (sample filters, income non-response) | No dedicated script in the final pipeline. The counts were taken from interactive runs on df_arrow. Adding a short script for them is on the to-do list of `docs/code_review.md` |
| Figure 1 (entrepreneur types, pluriactivity) | `EDA/graph09_entrepreneur_types.R`, `EDA/graph_pluriactivity_among_micro.R` |
| Figure 2 (gender, age) | `EDA/graph05_gender_trends.R`, `EDA/graph08_entrepreneur_types_by_age.R` |
| Figures 3 to 6 (education, selection, hours constraints) | `EDA/graph_education_by_state.R`, `EDA/graph_within_cell_selection.R`, `EDA/graph_underemployment_stplc.R`, `EDA/graph_overemployment_stmn.R` |
| Tables 4 to 6 (sector and CSP matching of Wage + Micro) | `EDA/table_wm_primary_vs_secondary_ranking.R` |
| Figures 7 to 9 and Appendix E (earnings distributions) | `EDA/graph_earnings_distributions.R` |
| Table 7 (transitions) | `Transition Analyses/transition_matrices_pre_post_micro.R` (On_All_Actives variant, which adds unemployment) |
| Figure 10 (entry decomposition) | `Transition Analyses/micro_only_inflows.R`, `wage_entrepreneur_inflows.R` |
| Table 8 (aggregate ITS, shares) | `ITS/its_extensive_margin_micro.R`, `ITS/its_extensive_margin_response.R` |
| Table 9 (aggregate ITS, hours) | `ITS/its_intensive_margin_micro.R`, `ITS/its_intensive_margin_response.R` |
| Tables 10 to 12 (individual ITS) | `ITS_Individual/its_indiv_logit_micro_only.R`, `its_indiv_logit_wage_micro.R`, `its_indiv_linear_hours_micro.R` |
| Appendix B (robustness) | `ITS_Robustness/*_micro.R`, `ITS_Individual/its_indiv_rolling_placebo.R` |
| Appendix C (interaction terms) | Model 4 of the `ITS_Individual/its_indiv_*` scripts |

### Structural model

| Thesis | File |
|---|---|
| Calibration table, sigma_y^2 = 0.303, varrho | `Data/calib_scalars_4state.json`, `Data/ability_params_v3.json` |
| Moment fit table and parameter estimates | `Data/theta_hat_full.json`, `recover_full_report.md` |
| Validation tables | `validation_real_report.md`, `counterfactual_regime_report.md` |
| Counterfactual ratio, composition table, S band | `counterfactual_report.md` |
| sigma_cost sensitivity (6.08 to 8.75) | `sigma_cost_sweep_report.md` |

---

## 6. Folder layout

```
Empirical Analysis (Code)/
├── README.md                     this file
├── docs/                         explanations and code review
├── Data (CONFIDENTIAL)/          EEC files, not shared
└── Code/
    ├── paths.R                   all folder paths
    ├── Empirical_Analysis/
    │   ├── main.R                reduced-form pipeline
    │   ├── EDA/                  descriptive graphs and tables
    │   ├── Transition Analyses/  transition matrices, entry decompositions
    │   ├── ITS/                  aggregate interrupted time series
    │   ├── ITS_Robustness/       window, placebo, HAC lag, RESET
    │   ├── ITS_Individual/       individual-level logit and OLS
    │   ├── ITS_RDiT/             regression discontinuity in time (supplementary)
    │   └── utils/                shared helpers, data conversion
    └── Structural_Estimation/
        ├── main.R                Steps 0 to 5
        ├── step*.R               data preparation, solver, lever estimations
        ├── est_common.R          moments and shared estimation tools
        ├── estimation_full.R     full-sample GMM
        ├── validation_real.R     out-of-sample validation
        ├── counterfactual*.R     policy experiment
        ├── Data/                 intermediate files (person-level parquet files are confidential)
        └── Output/               logs and notes
```

Scripts in these folders that are not listed in section 4 are exploratory or superseded versions (for example `step7_*`, `step10_*`, `step11_*`, `diag_*`, `time_*`, `test_*`, `estimation_real*.R`, `estimation_aug.R`, `estimation_costdisp.R`, the `Simulations/` folder and the `ITS_GEE_selection/`, `ITS_Hedging/`, `ITS_Sector/` folders). They document how the model was developed but no number in the thesis depends on them. The folder `_ARCHIVED_Structural_Estimation_tIR010` holds a full re-run with an income-tax rate of 0.10 (see `docs/code_review.md`, issues 2 and 3).

---

## 7. Known issues

`docs/code_review.md` lists the weaknesses found while preparing this package, with the fix and the expected effect on the results. The most important ones:

1. the GMM standard errors in the thesis are too small by a factor of about 253, and the J statistic too large by a factor of 64,148,
2. the income-tax rate is 0.10 in the text and 0.15 in the code, and the counterfactual revenue ratio is sensitive to it,
3. the validation target includes the pre-reform trend, which overstates how much the model under-predicts the reform.

---

## 8. Citation

Fernex, R. (2026). Self-Employment and Dual-Jobholding: Compositional Shifts in the French Labour Market in Response to the 2018 Microentrepreneurship Reform. Master thesis, Sciences Po, Department of Economics.
