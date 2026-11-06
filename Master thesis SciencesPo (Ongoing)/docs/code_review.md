# Code and design review

Review of the replication code and of the research design behind the master thesis "Self-Employment and Dual-Jobholding: Compositional Shifts in the French Labour Market in Response to the 2018 Microentrepreneurship Reform". Written in October 2026, while preparing the replication package.

Every issue below says four things:

1. what is wrong, in plain words,
2. where it is (file and line),
3. how to fix it,
4. what I expect the fix to do to the results reported in the manuscript.

The expected impacts are predictions. Some of them I could compute here because they only need numbers that are already saved (the corrected standard errors, the corrected validation target). Those are marked "computed". The others need a re-run of the estimation and are marked "expected".

Severity scale:

| Level | Meaning |
|---|---|
| A | Changes a headline claim of the manuscript, or a number in the abstract |
| B | Changes how a result must be described, or weakens a robustness claim |
| C | Code hygiene, wording, or a small inconsistency between text and code |

---

## Summary table

| # | Issue | Level | Status of the impact |
|---|---|---|---|
| 1 | GMM standard errors are about 253 times too small and J is 64,148 times too large | A | computed |
| 2 | The counterfactual headline (ceiling 6 to 9 times more revenue-efficient) is a ratio with a near-zero denominator | A | computed from saved runs |
| 3 | The manuscript says t_IR = 0.10 but every reported number uses t_IR = 0.15 | A | computed from saved runs |
| 4 | The validation target contains the pre-reform trend, so the "fiftyfold attenuation" is overstated | A (good news) | computed |
| 5 | Wages enter utility before tax while business income enters after tax | B | expected |
| 6 | The selection shift delta_sel is also applied to entrepreneurs whose revenue is observed, which loosens the ceiling by 50% | B | expected |
| 7 | The two turnover moments compare model and data turnover on different scales | B | expected |
| 8 | "High turnover" and "top ability" in the counterfactual are the same variable | B | computed |
| 9 | The model share moments use outcome-based draw weights | B | expected |
| 10 | Moment fit is weaker than the text says (12 of 13 moments miss by more than 5 SE) | B | computed |
| 11 | Optimiser: Nelder-Mead with 80 to 100 iterations in 10 dimensions | B | expected |
| 12 | The aggregate ITS "level shift" b2 is not the jump at 2018Q1 | B | computed |
| 13 | Inference in the ITS: 20 quarters, Newey-West, and individual clustering | B | expected |
| 14 | Two values of varrho (0.144 and 0.23) are used at the same time | B | expected |
| 15 | The final model has no unemployment state, but Section 8 describes one | B (text) | none |
| 16 | Heckman correction for w_2: a non-significant term cuts second-job wages by about 66% | B | expected |
| 17 | Constrained hybrid workers can work more than T hours in total | C | expected small |
| 18 | Several statements in Sections 9 and 10 do not match the code | C | none |
| 19 | Replication: the orchestrator could not run end to end | C | fixed in this pass |
| 20 | Confidential data must stay out of the GitHub repository | C | handled by .gitignore |

---

## 1. Standard errors and the J statistic are mis-scaled (level A)

**What is wrong.** The sandwich formula in `Structural_Estimation/estimation_full.R` and `recover_full_se.R` is

    V = (G'WG)^-1 G'W S W G (G'WG)^-1 / N

where `S_hat` is the covariance of the 500 bootstrap draws of the moment vector. Each bootstrap draw recomputes the moments on a full-size resample of the 64,148 workers. So `S_hat` is already the variance of the moment estimates themselves (it already contains the 1/N). Dividing by N a second time shrinks the variance by a factor N, so every standard error is divided by sqrt(N) = 253.27.

The same mistake inflates the J statistic. The code computes `J = N * g'Wg` with `W = S_hat^-1`. Since `S_hat` already carries the 1/N, the correct statistic is `J = g' S_hat^-1 g`, with no N in front.

A quick sanity check that confirms the diagnosis: the reported SE of gamma is 0.0009, which would mean gamma is pinned down to the fourth decimal by 13 moments that the model misses by up to 29 standard deviations. That cannot be right.

**Where.** `recover_full_se.R`, lines with `V<-(br%*%...)/N` and `Jstat<-N*...`. Same lines in `estimation_full.R`.

**Fix.** Remove `/N` in the variance and `N*` in the J statistic. Optionally multiply V by (1 + 1/R) with R = 25 to account for simulation noise in the model moments (the standard correction for simulated GMM).

**Impact (computed).** Corrected standard errors and t statistics at the reported estimate:

| Parameter | Estimate | SE in the thesis | Corrected SE | t |
|---|---|---|---|---|
| gamma | 1.491 | 0.0009 | 0.224 | 6.7 |
| gamma_MH | 11.62 | 0.025 | 6.44 | 1.8 |
| phi | 0.758 | 0.219 | 55.5 | 0.01 |
| eta_w2 | 1.849 | 0.010 | 2.54 | 0.7 |
| eta_se | 1.898 | 0.0001 | 0.032 | 60 |
| S_L | 195.4 | 1.29 | 325 | 0.6 |
| S_H | 360.0 | 1.33 | 337 | 1.1 |
| tau | 0.0694 | 0.0001 | 0.027 | 2.6 |
| lambda_L | 2.298 | 0.0003 | 0.067 | 34 |
| delta_sel | -0.407 | 0.0001 | 0.021 | -19 |

What this means for the manuscript:

- tau stays significant (t = 2.6). The statement "a 6.9% premium" survives, with a 95% interval of roughly 1.7% to 12.2%.
- gamma, eta_se, lambda_L and delta_sel remain precisely estimated.
- phi is not identified at all (SE 55). The paragraph that reads the estimate of phi as evidence for a variety motive cannot stand. The descriptive evidence of Stylised Fact 3 still supports the motive, but the model does not measure it.
- gamma_MH, eta_w2, S_L and S_H are not significantly different from zero. For S_L and S_H the text already says they are weakly identified, which now has a number behind it.
- The corrected J is 2,085 with 3 degrees of freedom (the 5% critical value is 7.8). The over-identifying restrictions are rejected very strongly. The manuscript does not report J at all. It should, with one sentence saying that the model is rejected as a full description of the data, which is expected for a static model with homogeneous preferences, and that the paper relies on it for comparisons across instruments.

---

## 2. The counterfactual ratio has a near-zero denominator (level A)

**What is wrong.** The headline compares the cost per induced entrepreneur (CPIE) of the ceiling reform (Arm A) and of the tau subsidy (Arm B). Because both arms are matched on the same number of induced entrepreneurs, the ratio CPIE_A / CPIE_B is simply the ratio of revenue changes, dTax_A / dTax_B. In the reported run, dTax_A = -3.19e8 (a gain of 319 M euros) and dTax_B = -4.32e7 (a gain of 43 M euros). The ratio is 7.39.

The problem is that dTax_B is the difference between two large numbers (total collected revenue of about 332 billion euros before and after a small change in tau). It is close to zero and its sign is not stable. Your own runs from July 2026, saved in `_ARCHIVED_Structural_Estimation_tIR010`, show this directly. With the model re-estimated at t_IR = 0.10:

| Setting (t_IR = 0.10 estimate) | dTax_A | dTax_B | Ratio |
|---|---|---|---|
| baseline | -1.49e8 | -1.07e6 | 139.5 |
| sigma_cost = 0.05 | -1.22e8 | -9.65e6 | 12.7 |
| sigma_cost = 0.09 | -1.64e8 | +1.12e7 | -14.7 |
| fiscal t_IR = 0.05 (solve fixed) | -2.87e7 | +1.13e7 | -2.5 |

So under the calibration the manuscript states, the ratio ranges from -15 to 140 and changes sign. The "6 to 9" interval in Section 11 comes from a single estimate (t_IR = 0.15) and varies only sigma_cost and S around it.

**Fix.** Stop reporting the ratio as the headline. Report the two revenue effects separately, in euros per induced entrepreneur, with the sensitivity runs:

- the ceiling reform raises collected revenue in every run (dTax_A is negative everywhere, a gain between 29 M and 389 M euros),
- the matched subsidy is roughly revenue-neutral, with a sign that depends on calibration.

That statement is true in all your runs, it is easier to defend in an interview, and it carries the same policy message: the ceiling achieves the same entry at no fiscal cost and with a completely different composition, while a subsidy of the same reach is at best neutral.

**Impact (computed from saved runs).** The abstract sentence "six to nine times more revenue-efficient" and the matching sentences in Sections 1 and 11 must change. The composition result (who enters) is unaffected and becomes the main counterfactual result.

---

## 3. t_IR: 0.10 in the text, 0.15 in every reported number (level A)

**What is wrong.** Section 9.3 gives t_IR = 0.10. `Data/calib_scalars_4state.json` in the live folder has `"t_IR": 0.15`, and this file feeds the net income shares rho, the cost dispersion and the revenue accounting. The reported estimates (gamma = 1.491, tau = 0.0694) and the counterfactual (ratio 7.39) come from this t_IR = 0.15 run. The t_IR = 0.10 run exists in the archive and gives different estimates (gamma = 1.259, tau = 0.045, S_L = 233, S_H = 326).

A second clue: the break-even cost ratios printed in Section 9.3 (0.68, 0.45, 0.40) match t_IR = 0.15. With t_IR = 0.10 they would be 0.69, 0.47 and 0.43.

**Fix.** Pick one value and make the text and the code agree. If you keep 0.15, change the calibration table and justify it (the DGFiP 2018 average rate on taxed households is closer to 0.15 than to 0.10). The sensitivity sweep promised in the table, over {0.05, 0.10, 0.15, 0.20}, should then be reported, and it will show the instability described in issue 2.

**Impact.** Text only if you keep 0.15. If you switch to 0.10, every parameter in the estimates table changes (see the archive) and the counterfactual ratio becomes 139.5.

---

## 4. The validation target includes the pre-reform trend (level A, good news)

**What is wrong.** `build_its_targets.R` defines the observed reform effect as the fitted share in 2019Q4 minus the average pre-reform share. This difference includes the growth that would have happened anyway under the pre-reform trend. The model experiment ("change M, keep everything else fixed") measures only the effect of the reform. The fair comparison is with the trend break at 2019Q4, that is post + 8 x P in the 4-term ITS.

**Impact (computed).** I refitted the same eight series:

| Series | Target used in the thesis | Trend break at 2019Q4 | Model |
|---|---|---|---|
| SE | +0.0095 | +0.0052 | +0.0002 |
| SE micro | +0.0089 | +0.0049 | +0.0029 |
| SE reel | +0.0007 | +0.0003 | -0.0027 |
| WSE | +0.0025 | +0.0022 | 0.0000 |
| W | +0.0033 | -0.0121 | -0.0002 |

So the model captures about 60% of the micro response (0.0029 out of 0.0049), not "about one third", and the aggregate gap is about 1 in 26, not 1 in 50. The wage-only share actually falls after the reform once the trend is removed (-0.012), which supports the substitution discussion of Section 12. This is a fix that makes the thesis stronger.

**Fix.** Use the trend break as the target. In `build_its_targets.R`, report `coef["post"] + 8 * coef["P"]` and its delta-method SE.

---

## 5. Wages are untaxed in utility, business income is taxed (level B)

**What is wrong.** In `step6_inner_solver.R`, consumption in W and WW is `w1 * h + w2 * h2` with gross hourly wages. Business income is `rho * y * h`, where rho removes contributions and income tax. So an hour of wage work is valued before tax and an hour of business before tax and contributions. The revenue accounting in `counterfactual.R` has the same asymmetry: wages pay 21.45% of contributions and no income tax, businesses pay contributions and income tax.

**Consequences.**

- gamma absorbs the tax wedge. Its value (1.49) cannot be read as "an hour of entrepreneurial work feels 1.5 times as costly as a wage hour". Part of it is the fact that wage income is overstated by about 33% (1 - (1 - 0.2145)(1 - 0.15) = 0.33).
- Any move from wage work into business adds income tax to collected revenue that wage work never paid. This tilts both counterfactual arms toward "revenue positive".

**Fix.** Use net wages in utility, `w_net = w * (1 - tau_W) * (1 - t_IR)`, and add the income tax on wages to the revenue function. This is a few lines in `solve_inner` and `tax_pieces`.

**Impact (expected).** gamma falls in level, probably below 1 (which would match the literature that entrepreneurs value autonomy). The revenue gains of both arms shrink. The composition result should not change, because it does not depend on wage taxation.

---

## 6. delta_sel moves the revenue of entrepreneurs we actually observe (level B)

**What is wrong.** delta_sel corrects the fact that mu_SE was estimated on entrepreneurs, who are positively selected. That correction should apply to people whose entrepreneurial ability is drawn (W and WW workers). In the solver it applies to every row, so it also lowers the revenue of observed SE and WSE workers by 33% (exp(-0.407) = 0.67). Their ceiling cap bar_m = M / mu_y rises by the same factor, 1 / 0.67 = 1.50.

**Consequence.** Observed micro-entrepreneurs are, in the model, 50% further from the ceiling than they are in the data. This is a direct mechanical cause of the "slack cap" (9.4% at the cap) that Section 10 blames on the bracketed revenue data.

**Fix.** In `solve_inner`, apply exp(delta_SE) only to rows whose model_state is W or WW. Moment 11 should then average observed log revenue for observed entrepreneurs and shifted drawn ability for the others.

**Impact (expected).** More micro workers at the cap, a larger reform response in the validation, and probably a smaller estimate of delta_sel in absolute value. This is likely the single most useful change for the magnitude problem.

---

## 7. The turnover moments mix two scales (level B)

**What is wrong.** In `estimation_full.R`, data turnover is `exp(log_aSE_obs) * h` and model turnover is `exp(log_aSE + s2y / 2) * h`, without delta_sel. The model side is therefore multiplied by exp(0.15 + 0.41) = 1.75 relative to the threshold computed on the data. Many model entrepreneurs who are in the "low turnover" half by the data definition land in the "high turnover" half.

**Fix.** Use the same definition on both sides, for example `exp(log_aSE + delta_SE) * h` for the model.

**Impact (expected).** The two scale moments (micro share below and above median turnover) currently show no gradient in the model (0.21 vs 0.22) against a strong one in the data (0.37 vs 0.11). Part of the flat gradient is this mismatch. Fixing it should help identify tau along the scale dimension, which is one of the identification arguments of Section 9.4.4.

---

## 8. "High turnover" and "top ability" are one variable (level B)

**What is wrong.** In `counterfactual.R` and `validation_real.R`, the turnover tertiles are cut on `muY = exp(log_aSE + s2y/2)`, which is hourly ability, not turnover. The ability deciles are cut on `log_aSE`. Both are increasing functions of the same variable, so "100% high-turnover" and "100% top-2 ability decile" are the same fact stated twice.

**Fix.** Either compute true turnover as `muYe * h_se_in_SE` at the baseline allocation, or call the variable what it is ("hourly entrepreneurial productivity") and present one result instead of two.

**Impact (computed).** The table in Section 11 has three rows for what is really two facts (productivity and sector). The conclusion that the ceiling pulls in the most productive entrepreneurs is unchanged.

---

## 9. Share moments use weights that depend on the observed state (level B)

**What is wrong.** The model moments 1 to 3 (solo SE share, dual share, WSE share among duals) are computed with choice-consistent weights: for each worker, draws that make the observed state likely get more weight. For a predicted population share this means the prediction uses the outcome it is trying to predict, which pulls the model shares toward the data.

**Fix.** Use plain draw weights (1/25) for the three share moments, and keep the choice-consistent weights only for moments that condition on the observed state (hours and regime of observed entrepreneurs).

**Impact (expected).** Small in levels (the unweighted baseline SE share in the validation is 0.108, against 0.106 with the weights), but the identification of gamma, gamma_MH and phi becomes standard and easier to explain.

---

## 10. Moment fit (level B)

12 of the 13 moments are missed by more than 5 bootstrap standard errors. The largest misses:

| Moment | Model | Data | Miss in SE |
|---|---|---|---|
| Mean log SE hours, micro | 7.87 (about 2,600 h/year) | 7.26 (about 1,420 h/year) | 29 |
| Var log SE hours | 0.003 | 0.277 | 19 |
| Solo SE share | 0.106 | 0.084 | 18 |
| Micro share, high turnover | 0.218 | 0.108 | 17 |

The text says the model "reproduces the participation and sectoral micro-share moments" and "captures the level of entrepreneurial hours reasonably well". Both claims are too strong. Micro entrepreneurs work almost twice as many hours in the model as in the data. Suggested wording: the model matches the ordering of the moments (more micro in services than in goods, more SE than WSE) but not their levels.

---

## 11. Optimiser (level B)

Stage 2 runs Nelder-Mead from 3 starts with at most 80 iterations each, in 10 dimensions. Nelder-Mead typically needs several hundred evaluations per dimension to converge. The JSON note says starts 1 and 2 "converged", but with `maxit = 80` the optimiser almost certainly stopped at the iteration limit. Start 3 stalled. The final estimate is the best of two unfinished runs, started near the stage-5 subsample estimate.

**Fix.** Report `convergence` from optim, run more iterations from more starts, and show a profile of the objective in tau and lambda_L (one dimension at a time) around the estimate. If time is short, at least state in the text that the estimate is a local minimum from a warm start.

---

## 12. The aggregate "level shift" is not the jump at 2018Q1 (level B)

**What is wrong.** In `utils/its_helpers.R`, `P = max(0, t - ref_t + 1)`, so P = 1 in 2018Q1. With this coding, b2 is the jump one quarter before the reform, and the fitted jump at 2018Q1 is b2 + b3. The manuscript defines P = D (T - T*), which is 0 at T*. The individual-level scripts do use (T - 13) D.

**Impact (computed).** For Micro only, the jump at 2018Q1 is -0.113 + 0.083 = -0.03 pp, not -0.113 pp. The discussion of a negative level shift and anticipation effects in Section 7.1 rests on the coding difference. The claim that the level shift "becomes insignificant in the individual-level logit" is also a comparison of two different objects.

**Fix.** Code P = max(0, t - ref_t) in `build_panel` and re-run the aggregate tables. Slopes do not change. Only b2 and its SE change.

---

## 13. Inference in the ITS (level B)

- The aggregate model has 20 observations and 7 parameters. Newey-West with 5 lags is biased toward small standard errors in samples this short. A simple remedy is to report the robustness with fixed-b critical values, or a wild bootstrap of the 20 residuals.
- The individual-level models cluster by individual. The treatment variables (T, D, P) are the same for everybody in a quarter, so common quarterly shocks are not captured by individual clustering (the Moulton problem). The aggregate model is the more honest unit of inference for the time terms. The individual models remain useful to show that controls do not move b3.
- The Section 6 argument that confounding reforms make the estimates a lower bound is a reasoned guess, not a result. Suggested wording: "the net bias is more likely to be downward".

---

## 14. Two values of varrho (level B)

Step 3 estimates varrho = 0.144 (SE 0.10, from 275 WSE workers), and Step 5 draws wage abilities of SE workers with this value. All estimation, validation and counterfactual scripts then re-draw the entrepreneurial abilities of W and WW workers with varrho = 0.23. The manuscript says varrho = 0.23 is calibrated with a sensitivity of plus or minus 0.2, but no varrho sweep exists in the final pipeline.

**Fix.** Use one value in Step 5 (0.23 if that is the calibration) and run the counterfactual at 0.03 and 0.43.

---

## 15. No unemployment state (text, level B)

The final solver has four states (W, WW, WSE, SE). U was removed in a code revision and tried again in `step12_lever4_U.R`, but the final estimate does not use it. Section 8 still lists U in the choice set and explains that U is a reservation state with value 0. Section 9.2 discusses unemployed workers as unconstrained, with a robustness check in "Appendix H". The text should describe the four-state model and say that participation is held fixed.

---

## 16. Heckman correction for the secondary wage (level B)

**What is wrong.** Three problems stack up in `step3_heckman_w2.R`.

- The exclusion restriction is `constrained` (ever reported wanting more or fewer hours). Hours constraints are probably related to wages (low-wage part-time jobs), so the restriction is questionable.
- The coefficient on the inverse Mills ratio is 0.447 with a standard error of 0.289 (t = 1.55), so the selection term is not significant. Yet the correction it implies is very large: in the cell of men aged 35 to 44 with high education, the mean log second-job wage falls from 3.22 to 2.13, a cut of about 66% in the wage offer. Every cell moves down by between 0.82 and 1.19 log points (median 1.06).
- The corrected variance is the mean squared residual of the selected sample, which understates the variance of wage offers.

A related warning sign: the uncorrected secondary hourly wage (3.22, about 25 euros per hour) is higher than the primary hourly wage in the same cell (2.88, about 18 euros per hour). This probably comes from dividing monthly secondary earnings by small and noisy secondary hours (nbtot - hhc), not from genuinely better second jobs.

**Fix.** Report the corrected and uncorrected values side by side, run the estimation once with the uncorrected values, and consider winsorising secondary hours before computing w_2.

**Impact (expected).** Lower second-job wage offers make WW less attractive in the model. This pushes gamma_MH down and the hybrid share of dual jobs up, which is exactly where the model misfits (hybrid share 0.29 in the model against 0.16 in the data). The single-job results and the counterfactual composition should not change much.

---

## 17. Time budget of constrained hybrid workers (level C)

In `solve_wse_branch`, constrained workers face the cap `min(bar_m, T)` on business hours, without subtracting their fixed main hours. A worker with 1,872 main hours can therefore add up to 3,848 business hours. The constrained WW branch does subtract main hours. Fix: use `pmin(cap_extra(barh), Tcap - barh)`. Impact expected to be small because business hours rarely reach that level.

---

## 18. Text that does not match the code (level C)

| Manuscript | Code |
|---|---|
| Cells are education x gender, age removed within cell | Cells are age band x education x sex (22 cells) |
| Primary wage MLE on wage-only workers | W and WSE workers |
| y_min = 0.1 euro per hour | Y_MIN = 1.0 |
| Block bootstrap over 2016Q1 to 2017Q4 | i.i.d. bootstrap over workers, sample 2015Q1 to 2017Q4 |
| Two-step GMM with optimal weight | Yes, but the second stage stopped early (issue 11) |
| "Appendix H" (unemployed robustness, Heckman details, list of cells) | Appendix H is the calibration grids, the other material is not in the thesis |
| Aggregate ITS by OLS + Newey-West | Correct, but several script headers still said Prais-Winsten (fixed in this pass) |
| eta_se and eta_w2 near 1.9 imply a Frisch elasticity of about 0.36 | 1 / (eta + sigma) = 0.36 is the Hicksian elasticity (the same formula the text uses to calibrate eta_w1). The Frisch elasticity is 1 / eta = 0.53 |

---

## 19. Replication (level C, fixed in this pass)

Found and fixed:

- every script pointed to `Empirical Analysis/Code`, a folder that no longer exists. All paths now come from `Code/paths.R`.
- `step3_ability_params.R` read `panel_step2_v2.parquet`, which no current script produces. It now reads `panel_step2_v6.parquet`. I re-ran Step 3 on the new input and all 553 numeric fields of `ability_params.json` are identical.
- `Structural_Estimation/main.R` runs Steps 0 to 5 only. The README lists the full run order, including the Heckman step and the lever scripts that produce the GMM starting values.

Not fixed (code changes beyond paths were out of scope):

- `step0_build_panel.R` sources `main.R` when df_arrow is missing, and `main.R` sources Step 0 again, so Step 0 runs twice when launched on its own.
- `apply_cost_dispersion` calls `set.seed` inside the function, which resets the global random state.
- `estimation_full.R` depends on stage 5 of `evolution_results.rds`, so the final estimate depends on the lever sequence. Document this or start from a fixed vector.
- Tables 1 (sample filters) and 3 (income non-response) have no script in the final pipeline. A short script that prints them from df_arrow would close the loop.

---

## 20. Confidential data (level C)

`Structural_Estimation/Data/` contains person-level parquet files built from the EEC (`panel_*.parquet`, `draws_*.parquet`). They must not go to GitHub. The `.gitignore` added next to the README excludes them, together with `Data (CONFIDENTIAL)/` and the archive folder. Aggregate JSON files (estimates, moments) are safe to share.

---

## Suggested order of work

1. Fix issue 1 (two characters of code) and report corrected SEs and J. One hour, including re-running `recover_full_se.R`.
2. Rewrite the counterfactual headline as two revenue effects plus the composition contrast (issues 2, 3, 8). Text only.
3. Fix the validation target (issue 4). Ten minutes of code, a few sentences of text, and the result improves.
4. Fix the ITS coding of P (issue 12) and remove the anticipation paragraph. Re-run the aggregate tables.
5. If you have time for a re-estimation: issues 5, 6, 7 and 9 together, then validation and counterfactual. About 6 to 8 hours of computing.
6. Update the text listed in issues 10, 15 and 18.
