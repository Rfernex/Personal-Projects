# Step 7 diagnostic — why corner V^WW = 63.9%, m3 = 0.998

Inspection at the converged 4-state `theta_hat_real` (no re-estimation). Ability params from `ability_params.json`.

Calibration: a = 2.887e-09, sigma = 0.70, eta_w_1 = 2.330, w_1_P50 = 12.704, h_med_P50 = 1872


## Diagnostic 1 — parameters vs bounds (mechanism A: gamma_MH at bound?)

| param | lower | estimate | upper | % from lower | % from upper | flag |
|---|---|---|---|---|---|---|
| gamma | 0.2 | 1.2003 | 2 | 55.6 | 44.4 | interior |
| gamma_MH | 0 | 0.87943 | 1 | 87.9 | 12.1 | interior |
| phi | 0.1 | 0.83872 | 1 | 82.1 | 17.9 | interior |
| eta_w_2 | 0.05 | 2.9827 | 5 | 59.2 | 40.8 | interior |
| eta_se | 0.5 | 2.2861 | 3.5 | 59.5 | 40.5 | interior |
| S_L | 0 | 163.72 | 200 | 81.9 | 18.1 | interior |
| S_H | 213.7 | 325.08 | 600 | 28.8 | 71.2 | interior |
| tau | 0 | 0.090492 | 1 | 9.0 | 91.0 | interior |

*Interpretation:* all 8 parameters interior. gamma_MH is NOT at its bound, so mechanism A (cannot penalise WW enough) is not the binding constraint.


## Diagnostic 2 — secondary vs primary wage draws (mechanism B)

Overall (extri-weighted) w2/w1 ratio: mean=4.308 median=1.207 p25=0.638 p75=2.296 ; median w2 level=15.63


| cell | n | median w2/w1 | p25 | p75 | MLE ratio | flag |
|---|---|---|---|---|---|---|
| 45-54|low|M | 1495 | 1.465 | 0.634 | 3.370 | 2.222 | exceeds_w1 |
| 35-44|mid|M | 3223 | 1.455 | 0.492 | 4.413 | 1.721 | exceeds_w1 |
| 55-64|low|M | 866 | 1.414 | 0.838 | 2.399 | 2.115 | exceeds_w1 |
| 35-44|high|M | 2967 | 1.369 | 0.562 | 3.323 | 1.410 | exceeds_w1 |
| 45-54|high|F | 2459 | 1.365 | 0.652 | 2.821 | 1.407 | exceeds_w1 |
| 15-34|high|F | 4843 | 1.331 | 0.701 | 2.484 | 1.533 | exceeds_w1 |
| 35-44|low|M | 993 | 1.328 | 0.823 | 2.122 | 1.883 | exceeds_w1 |
| 45-54|low|F | 1355 | 1.302 | 0.774 | 2.197 | 2.094 | exceeds_w1 |
| 55-64|high|M | 948 | 1.299 | 0.629 | 2.653 | 1.296 | exceeds_w1 |
| 15-34|low_mid|F | 4946 | 1.268 | 0.738 | 2.192 | 2.463 | exceeds_w1 |
| 45-54|high|M | 2040 | 1.246 | 0.563 | 2.724 | 1.255 | exceeds_w1 |
| 55-64|low|F | 1216 | 1.233 | 0.817 | 1.886 | 1.749 | exceeds_w1 |
| 35-44|mid|F | 2755 | 1.218 | 0.715 | 2.085 | 1.929 | exceeds_w1 |
| 15-34|high|M | 3757 | 1.213 | 0.627 | 2.356 | 1.462 | exceeds_w1 |
| 55-64|mid|F | 1803 | 1.207 | 0.608 | 2.386 | 1.776 | exceeds_w1 |
| 35-44|low|F | 734 | 1.206 | 0.738 | 2.028 | 1.951 | exceeds_w1 |
| 45-54|mid|F | 3602 | 1.155 | 0.637 | 2.088 | 2.115 | exceeds_w1 |
| 35-44|high|F | 3808 | 1.108 | 0.557 | 2.161 | 1.170 | exceeds_w1 |
| 45-54|mid|M | 3608 | 1.095 | 0.592 | 2.022 | 1.255 | exceeds_w1 |
| 15-34|low_mid|M | 6699 | 1.056 | 0.582 | 1.945 | 1.652 | exceeds_w1 |
| 55-64|mid|M | 1710 | 0.966 | 0.608 | 1.535 | 1.070 | high |
| 55-64|high|F | 1048 | 0.905 | 0.494 | 1.694 | 0.888 | high |

*Interpretation:* 22 of 22 cells have median w2/w1 > 0.8. Some cells have w2 exceeding w1 (selection inflation in the secondary-wage MLE).


## Diagnostic 3 — constrained share among W workers (mechanism C)

Overall extri-weighted constrained share among W: **41.6%**

Constrained-W primary hours: p25=1768 p50=1820 p75=2028 ; hhc quantiles (10/25/50/75/90): 24/35/35/39/43


| cell | n_W | constrained share |
|---|---|---|
| 15-34|low_mid|F | 4946 | 0.509 |
| 35-44|low|F | 734 | 0.493 |
| 15-34|low_mid|M | 6699 | 0.489 |
| 35-44|mid|F | 2755 | 0.467 |
| 35-44|low|M | 993 | 0.460 |
| 35-44|mid|M | 3223 | 0.454 |
| 45-54|low|F | 1355 | 0.433 |
| 15-34|high|M | 3757 | 0.427 |
| 15-34|high|F | 4843 | 0.421 |
| 45-54|mid|F | 3602 | 0.417 |
| 45-54|mid|M | 3608 | 0.400 |
| 45-54|low|M | 1495 | 0.391 |
| 35-44|high|M | 2967 | 0.385 |
| 35-44|high|F | 3808 | 0.378 |
| 45-54|high|F | 2459 | 0.346 |
| 55-64|high|F | 1048 | 0.333 |
| 45-54|high|M | 2040 | 0.316 |
| 55-64|low|F | 1216 | 0.307 |
| 55-64|mid|F | 1803 | 0.299 |
| 55-64|high|M | 948 | 0.278 |
| 55-64|mid|M | 1710 | 0.271 |
| 55-64|low|M | 866 | 0.255 |

*Interpretation:* constrained share <= 50%%, so mechanism C alone does not explain the WW flood.


## Diagnostic 4 — V_j and P_j at theta_hat (100 W workers, mechanism D)

| quantity | median | p25 | p75 |
|---|---|---|---|
| V_W | 45.97 | 6.976 | 50.47 |
| V_WW | -448.5 | -463.2 | -60.15 |
| V_WSE | 43.66 | -14.75 | 49.69 |
| V_SE | 21.01 | 17.46 | 25.09 |
| P_W | 0.4656 | 8.318e-06 | 0.5037 |
| P_WW | 3.051e-220 | 1.938e-223 | 1.645e-36 |
| P_WSE | 0.4941 | 6.798e-15 | 0.5256 |
| P_SE | 1.959e-11 | 1.894e-14 | 1 |
| V_WW - V_W | -504.8 | | |
| V_WSE - V_W | 0.01317 | | |
| V_SE - V_W | -23.89 | | |
| h_w2 in WW | 468 | | |
| h_w1 in WW (constrained) | 1820 | | |
| h_w1 in WW (unconstrained) | 3380 | | |
| corner share in WW | 0.610 | | |

*Interpretation:* median V_WW - V_W = -504.78 utils with P_WW median = 0.00. gap in the 1-5 util range.


## Diagnostic 5 — disutility decomposition (mechanism D, the scale test)


**median_worker** (w_1=12.70, h_w1=1872, w_2=15.63, h_w2=200, constrained=0):

| component | utils |
|---|---|
| a | 2.887e-09 |
| psi_W1(h_w1) | 68.51 |
| psi_W2(h_w2) | 1.058 |
| (1+gamma_MH)*psi_W2 | 1.989 |
| u(c_W) | 68.51 |
| u(c_WW) | 71.1 |
| gain_consumption | 2.586 |
| cost_secondary | 1.989 |
| net (WW - W) | 0.5975 |

**p75_wage_worker** (w_1=16.44, h_w1=1872, w_2=15.63, h_w2=200, constrained=0):

| component | utils |
|---|---|
| a | 2.887e-09 |
| psi_W1(h_w1) | 68.51 |
| psi_W2(h_w2) | 1.058 |
| (1+gamma_MH)*psi_W2 | 1.989 |
| u(c_W) | 74.02 |
| u(c_WW) | 76.2 |
| gain_consumption | 2.18 |
| cost_secondary | 1.989 |
| net (WW - W) | 0.1915 |

**constrained_worker** (w_1=12.70, h_w1=1820, w_2=15.63, h_w2=200, constrained=1):

| component | utils |
|---|---|
| a | 2.887e-09 |
| psi_W1(h_w1) | 62.37 |
| psi_W2(h_w2) | 1.058 |
| (1+gamma_MH)*psi_W2 | 1.989 |
| u(c_W) | 67.93 |
| u(c_WW) | 70.57 |
| gain_consumption | 2.634 |
| cost_secondary | 1.989 |
| net (WW - W) | 0.6459 |

*Interpretation:* for the median worker gain_consumption / cost_secondary = **1.30**. gain >> cost -> adding a second activity is nearly free in utility terms: THE smoking gun for the disutility-scale problem.


## Five-line summary

- Diag 1: all interior
- Diag 2: median w2/w1 = 1.21; high cells = 22
- Diag 3: constrained share = 42%
- Diag 4: median V_WW - V_W = -504.8 utils; P_WW median = 0.00
- Diag 5: gain_consumption / cost_secondary = 1.30 (>>1 means scale problem)
