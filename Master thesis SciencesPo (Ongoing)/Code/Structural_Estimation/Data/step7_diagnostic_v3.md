# Step 7 diagnostic — why corner V^WW = 63.9%, m3 = 0.998

Inspection at the converged 4-state `theta_hat_real` (no re-estimation). Ability params from `ability_params_v3.json`.

Calibration: a = 2.887e-09, sigma = 0.70, eta_w_1 = 2.330, w_1_P50 = 12.704, h_med_P50 = 1872


## Diagnostic 1 — parameters vs bounds (mechanism A: gamma_MH at bound?)

| param | lower | estimate | upper | % from lower | % from upper | flag |
|---|---|---|---|---|---|---|
| gamma | 0.2 | 0.20677 | 2 | 0.4 | 99.6 | at_lower_bound |
| gamma_MH | 0 | 0.824 | 1 | 82.4 | 17.6 | interior |
| phi | 0.1 | 0.90769 | 1 | 89.7 | 10.3 | interior |
| eta_w_2 | 0.05 | 3.9037 | 5 | 77.9 | 22.1 | interior |
| eta_se | 0.5 | 2.174 | 3.5 | 55.8 | 44.2 | interior |
| S_L | 0 | 196.66 | 200 | 98.3 | 1.7 | at_upper_bound |
| S_H | 246.7 | 567.32 | 600 | 90.8 | 9.2 | interior |
| tau | 0 | 0.057725 | 1 | 5.8 | 94.2 | interior |

*Interpretation:* gamma, S_L. gamma_MH is NOT at its bound, so mechanism A (cannot penalise WW enough) is not the binding constraint.


## Diagnostic 2 — secondary vs primary wage draws (mechanism B)

Overall (extri-weighted) w2/w1 ratio: mean=1.359 median=0.415 p25=0.222 p75=0.778 ; median w2 level=5.35


| cell | n | median w2/w1 | p25 | p75 | MLE ratio | flag |
|---|---|---|---|---|---|---|
| 45-54|low|F | 1355 | 0.548 | 0.335 | 0.899 | 2.094 | ok |
| 55-64|low|F | 1216 | 0.544 | 0.361 | 0.833 | 1.749 | ok |
| 45-54|high|F | 2459 | 0.513 | 0.245 | 1.058 | 1.407 | ok |
| 35-44|low|F | 734 | 0.509 | 0.307 | 0.874 | 1.951 | ok |
| 55-64|high|M | 948 | 0.493 | 0.243 | 0.994 | 1.296 | ok |
| 45-54|low|M | 1495 | 0.474 | 0.207 | 1.083 | 2.222 | ok |
| 55-64|mid|F | 1803 | 0.471 | 0.246 | 0.898 | 1.776 | ok |
| 35-44|mid|F | 2755 | 0.470 | 0.276 | 0.806 | 1.929 | ok |
| 35-44|mid|M | 3223 | 0.468 | 0.176 | 1.271 | 1.721 | ok |
| 35-44|high|M | 2967 | 0.463 | 0.214 | 0.992 | 1.410 | ok |
| 45-54|mid|F | 3602 | 0.456 | 0.256 | 0.810 | 2.115 | ok |
| 15-34|high|F | 4843 | 0.455 | 0.239 | 0.851 | 1.533 | ok |
| 55-64|low|M | 866 | 0.451 | 0.257 | 0.794 | 2.115 | ok |
| 15-34|low_mid|F | 4946 | 0.446 | 0.269 | 0.743 | 2.463 | ok |
| 45-54|high|M | 2040 | 0.438 | 0.200 | 0.948 | 1.255 | ok |
| 35-44|low|M | 993 | 0.408 | 0.245 | 0.670 | 1.883 | ok |
| 15-34|high|M | 3757 | 0.388 | 0.199 | 0.761 | 1.462 | ok |
| 35-44|high|F | 3808 | 0.379 | 0.191 | 0.740 | 1.170 | ok |
| 45-54|mid|M | 3608 | 0.335 | 0.176 | 0.636 | 1.255 | ok |
| 55-64|high|F | 1048 | 0.332 | 0.184 | 0.612 | 0.888 | ok |
| 15-34|low_mid|M | 6699 | 0.320 | 0.191 | 0.541 | 1.652 | ok |
| 55-64|mid|M | 1710 | 0.302 | 0.185 | 0.490 | 1.070 | ok |

*Interpretation:* 0 of 22 cells have median w2/w1 > 0.8. No cell has median w2 exceeding w1.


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
| V_WW | -1.374e+04 | -1.375e+04 | -1.335e+04 |
| V_WSE | -2.064 | -25.97 | 45.03 |
| V_SE | 14.71 | 12.24 | 17.55 |
| P_W | 0.504 | 0.003985 | 1 |
| P_WW | 0 | 0 | 0 |
| P_WSE | 8.996e-10 | 1.35e-33 | 0.4958 |
| P_SE | 2.245e-14 | 7.804e-17 | 0.9857 |
| V_WW - V_W | -1.379e+04 | | |
| V_WSE - V_W | -0.01755 | | |
| V_SE - V_W | -30.85 | | |
| h_w2 in WW | 468 | | |
| h_w1 in WW (constrained) | 1820 | | |
| h_w1 in WW (unconstrained) | 3380 | | |
| corner share in WW | 0.610 | | |

*Interpretation:* median V_WW - V_W = -13791.37 utils with P_WW median = 0.00. gap in the 1-5 util range.


## Diagnostic 5 — disutility decomposition (mechanism D, the scale test)


**median_worker** (w_1=12.70, h_w1=1872, w_2=5.35, h_w2=200, constrained=0):

| component | utils |
|---|---|
| a | 2.887e-09 |
| psi_W1(h_w1) | 68.51 |
| psi_W2(h_w2) | 113.1 |
| (1+gamma_MH)*psi_W2 | 206.4 |
| u(c_W) | 68.51 |
| u(c_WW) | 69.42 |
| gain_consumption | 0.9105 |
| cost_secondary | 206.4 |
| net (WW - W) | -205.5 |

**p75_wage_worker** (w_1=16.44, h_w1=1872, w_2=5.35, h_w2=200, constrained=0):

| component | utils |
|---|---|
| a | 2.887e-09 |
| psi_W1(h_w1) | 68.51 |
| psi_W2(h_w2) | 113.1 |
| (1+gamma_MH)*psi_W2 | 206.4 |
| u(c_W) | 74.02 |
| u(c_WW) | 74.78 |
| gain_consumption | 0.7629 |
| cost_secondary | 206.4 |
| net (WW - W) | -205.6 |

**constrained_worker** (w_1=12.70, h_w1=1820, w_2=5.35, h_w2=200, constrained=1):

| component | utils |
|---|---|
| a | 2.887e-09 |
| psi_W1(h_w1) | 62.37 |
| psi_W2(h_w2) | 113.1 |
| (1+gamma_MH)*psi_W2 | 206.4 |
| u(c_W) | 67.93 |
| u(c_WW) | 68.86 |
| gain_consumption | 0.9282 |
| cost_secondary | 206.4 |
| net (WW - W) | -205.4 |

*Interpretation:* for the median worker gain_consumption / cost_secondary = **0.00**. gain does not exceed cost, so side hours are not free.


## Five-line summary

- Diag 1: gamma at bound
- Diag 1: S_L at bound
- Diag 2: median w2/w1 = 0.41; high cells = 0
- Diag 3: constrained share = 42%
- Diag 4: median V_WW - V_W = -13791.4 utils; P_WW median = 0.00
- Diag 5: gain_consumption / cost_secondary = 0.00 (>>1 means scale problem)
