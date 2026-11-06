# Step 7 diagnostic — why corner V^WW = 63.9%, m3 = 0.998

Inspection at the converged 4-state `theta_hat_real` (no re-estimation). Ability params from `ability_params_v3.json`.

Calibration: a = 2.887e-09, sigma = 0.70, eta_w_1 = 2.330, w_1_P50 = 12.704, h_med_P50 = 1872


## Diagnostic 1 — parameters vs bounds (mechanism A: gamma_MH at bound?)

| param | lower | estimate | upper | % from lower | % from upper | flag |
|---|---|---|---|---|---|---|
| gamma | 0.2 | 0.2153 | 2 | 0.8 | 99.2 | at_lower_bound |
| gamma_MH | 0 | 0.98815 | 1 | 98.8 | 1.2 | at_upper_bound |
| phi | 0.1 | 0.92314 | 1 | 91.5 | 8.5 | interior |
| eta_w_2 | 0.05 | 3.043 | 5 | 60.5 | 39.5 | interior |
| eta_se | 0.5 | 2.5777 | 3.5 | 69.3 | 30.7 | interior |
| S_L | 0 | 174.44 | 200 | 87.2 | 12.8 | interior |
| S_H | 224.4 | 231.94 | 600 | 2.0 | 98.0 | at_lower_bound |
| tau | 0 | 0.031677 | 1 | 3.2 | 96.8 | at_lower_bound |

*Interpretation:* gamma, gamma_MH, S_H, tau. gamma_MH IS at its upper bound -> the GMM cannot penalise WW enough (mechanism A active).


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
| V_WW | -483.9 | -496.1 | -95.22 |
| V_WSE | -7.828 | -283.8 | 44.54 |
| V_SE | 21.5 | 18.11 | 25.35 |
| P_W | 0.524 | 1.005e-05 | 1 |
| P_WW | 3.674e-235 | 1.97e-237 | 8.595e-52 |
| P_WSE | 4.954e-14 | 2.959e-147 | 0.4752 |
| P_SE | 3.43e-11 | 4.979e-14 | 1 |
| V_WW - V_W | -539.6 | | |
| V_WSE - V_W | -0.1002 | | |
| V_SE - V_W | -23.6 | | |
| h_w2 in WW | 468 | | |
| h_w1 in WW (constrained) | 1820 | | |
| h_w1 in WW (unconstrained) | 3380 | | |
| corner share in WW | 0.610 | | |

*Interpretation:* median V_WW - V_W = -539.57 utils with P_WW median = 0.00. gap in the 1-5 util range.


## Diagnostic 5 — disutility decomposition (mechanism D, the scale test)


**median_worker** (w_1=12.70, h_w1=1872, w_2=5.35, h_w2=200, constrained=0):

| component | utils |
|---|---|
| a | 2.887e-09 |
| psi_W1(h_w1) | 68.51 |
| psi_W2(h_w2) | 1.435 |
| (1+gamma_MH)*psi_W2 | 2.853 |
| u(c_W) | 68.51 |
| u(c_WW) | 69.42 |
| gain_consumption | 0.9105 |
| cost_secondary | 2.853 |
| net (WW - W) | -1.942 |

**p75_wage_worker** (w_1=16.44, h_w1=1872, w_2=5.35, h_w2=200, constrained=0):

| component | utils |
|---|---|
| a | 2.887e-09 |
| psi_W1(h_w1) | 68.51 |
| psi_W2(h_w2) | 1.435 |
| (1+gamma_MH)*psi_W2 | 2.853 |
| u(c_W) | 74.02 |
| u(c_WW) | 74.78 |
| gain_consumption | 0.7629 |
| cost_secondary | 2.853 |
| net (WW - W) | -2.09 |

**constrained_worker** (w_1=12.70, h_w1=1820, w_2=5.35, h_w2=200, constrained=1):

| component | utils |
|---|---|
| a | 2.887e-09 |
| psi_W1(h_w1) | 62.37 |
| psi_W2(h_w2) | 1.435 |
| (1+gamma_MH)*psi_W2 | 2.853 |
| u(c_W) | 67.93 |
| u(c_WW) | 68.86 |
| gain_consumption | 0.9282 |
| cost_secondary | 2.853 |
| net (WW - W) | -1.924 |

*Interpretation:* for the median worker gain_consumption / cost_secondary = **0.32**. gain does not exceed cost, so side hours are not free.


## Five-line summary

- Diag 1: gamma at bound
- Diag 1: gamma_MH at bound
- Diag 1: S_H at bound
- Diag 1: tau at bound
- Diag 2: median w2/w1 = 0.41; high cells = 0
- Diag 3: constrained share = 42%
- Diag 4: median V_WW - V_W = -539.6 utils; P_WW median = 0.00
- Diag 5: gain_consumption / cost_secondary = 0.32 (>>1 means scale problem)
