=== FULL-SAMPLE GMM === start 2026-07-01 09:39:49 ; sigma_cost=0.07 (calibrated) ; sigma=0.90
full sample: 64148 individuals, 1603700 draw-rows
building precompute on full sample ...
frac SE rows micro-rate>reel-rate = 0.108 ; precompute done at 0.00h ; mem freed
data moments + 500 bootstrap reps done at 0.00h ; TURN_THR=19841
STAGE 1 (diagonal W0), warm start, maxit 100 ...
[eval   20] obj=9.38e+03  elapsed=0.20h
[eval   40] obj=9.65e+03  elapsed=0.36h
[eval   50] obj=8.85e+03  elapsed=0.43h
[eval   70] obj=8.85e+03  elapsed=0.78h
[eval   80] obj=9.27e+03  elapsed=1.02h
[eval  100] obj=6.03e+03  elapsed=1.79h
STAGE 1 done at 1.87h ; obj=2.4e+03 ; trusted misses>2SE=7
  Solo SE share      model=0.0967 data=0.0838 |g|/SE=10.56 TRUSTED
  Dual share (WW+WSE) model=0.0323 data=0.0263 |g|/SE=8.07 TRUSTED
  Hybrid (WSE) share of dual model=0.2826 data=0.1610 |g|/SE=11.82 TRUSTED
  Var log 2nd-job hours (WW) model=0.0680 data=0.8093 |g|/SE=11.45 known-miss
  Var log SE hours   model=0.0033 data=0.2772 |g|/SE=18.90 known-miss
  Mean log SE hours (micro) model=7.7763 data=7.2611 |g|/SE=24.76 known-miss
  Mean log SE hours (reel) model=7.7391 data=7.7860 |g|/SE=7.11 TRUSTED
  Micro share: goods sales model=0.1647 data=0.2326 |g|/SE=4.91 known-miss
  Micro share: services model=0.2190 data=0.2561 |g|/SE=3.58 known-miss
  Micro share: liberal/BNC model=0.3091 data=0.2235 |g|/SE=8.01 known-miss
  Mean log SE earnings model=2.0601 data=1.9309 |g|/SE=6.76 TRUSTED
  micro_lo_turn      model=0.2770 data=0.3743 |g|/SE=9.40 TRUSTED
  micro_hi_turn      model=0.2801 data=0.1077 |g|/SE=26.41 TRUSTED
STAGE 2 (efficient W_hat, cond=5.29e+03), 3 starts maxit 80 ...
  start 1/3 at 1.87h
[eval  170] obj=4.5e+05  elapsed=2.74h
[eval  180] obj=2.62e+03  elapsed=2.92h
  start 2/3 at 3.20h
[eval  220] obj=5.19e+03  elapsed=3.45h
[eval  260] obj=1.32e+04  elapsed=4.01h
[eval  270] obj=3.21e+03  elapsed=4.24h
  start 3/3 at 4.44h
[eval  340] obj=4.58e+03  elapsed=5.09h
[eval  360] obj=1.29e+04  elapsed=5.61h
STAGE 2 done at 5.68h ; best obj=1.97e+03
Jacobian + SEs at 5.68h ...

=== FULL-SAMPLE RESULT (6.44h) ===
  gamma_se      1.2591 (SE   0.0020 ; sens  0.30708) 
  gamma_MH     10.7923 (SE   0.0302 ; sens  0.01075) 
  phi           0.7082 (SE   0.2547 ; sens  0.01053) 
  eta_w2        1.7786 (SE   0.0191 ; sens  0.12950) 
  eta_se        1.9507 (SE   0.0002 ; sens  3.03416) 
  S_L         233.3091 (SE   0.6721 ; sens  0.00066) WEAK-ID
  S_H         325.6663 (SE   0.8494 ; sens  0.00069) WEAK-ID
  tau           0.0448 (SE   0.0001 ; sens  1.64150) 
  lambda_L      2.2282 (SE   0.0002 ; sens  0.16194) 
  delta_sel    -0.4296 (SE   0.0001 ; sens  0.98685) 

moment fit:
  Solo SE share      model=0.0970 data=0.0838 |g|/SE=10.85 TRUSTED
  Dual share (WW+WSE) model=0.0262 data=0.0263 |g|/SE=0.12 TRUSTED
  Hybrid (WSE) share of dual model=0.2784 data=0.1610 |g|/SE=11.42 TRUSTED
  Var log 2nd-job hours (WW) model=0.0680 data=0.8093 |g|/SE=11.45 known-miss
  Var log SE hours   model=0.0032 data=0.2772 |g|/SE=18.91 known-miss
  Mean log SE hours (micro) model=7.7689 data=7.2611 |g|/SE=24.40 known-miss
  Mean log SE hours (reel) model=7.7392 data=7.7860 |g|/SE=7.09 TRUSTED
  Micro share: goods sales model=0.1565 data=0.2326 |g|/SE=5.50 known-miss
  Micro share: services model=0.2021 data=0.2561 |g|/SE=5.22 known-miss
  Micro share: liberal/BNC model=0.2860 data=0.2235 |g|/SE=5.84 known-miss
  Mean log SE earnings model=2.0595 data=1.9309 |g|/SE=6.73 TRUSTED
  micro_lo_turn      model=0.2579 data=0.3743 |g|/SE=11.25 TRUSTED
  micro_hi_turn      model=0.2591 data=0.1077 |g|/SE=23.19 TRUSTED

overall micro share among SE=0.259 ; S_L=233 S_H=326 gap=92 ; tau=0.0448 (SE 0.0001)
Hansen J=126666510.77 (df=3) ; weak-ID: S_L,S_H
