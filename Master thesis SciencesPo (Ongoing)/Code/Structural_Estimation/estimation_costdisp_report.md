COST DISPERSION ON: frac SE rows micro-rate>reel-rate=0.314 (calibrated, fixed; NOT a GMM param)
DATA micro share by turnover (thr=17321 annual eur): low=0.3266 high=0.0995 (n_SE=282)
refine warm under W0 (13 moments)...
trusted {m1,m2,m3,m7,m11,micro_lo,micro_hi} misses>2SE = 4
  Solo SE share    model=0.1325 data=0.0917 |g|/SE=7.05 TRUSTED
  Dual share (WW+WSE) model=0.0287 data=0.0250 |g|/SE=1.34 TRUSTED
  Hybrid (WSE) share of dual model=0.2923 data=0.2504 |g|/SE=0.86 TRUSTED
  Var log 2nd-job hours (WW) model=0.0798 data=0.8266 |g|/SE=4.47 known-miss
  Var log SE hours model=0.0066 data=0.3641 |g|/SE=4.70 known-miss
  Mean log SE hours (micro) model=7.7801 data=7.1545 |g|/SE=6.10 known-miss
  Mean log SE hours (reel) model=7.7458 data=7.7515 |g|/SE=0.13 TRUSTED
  Micro share: goods sales model=0.4859 data=0.2080 |g|/SE=5.12 known-miss
  Micro share: services model=0.5705 data=0.2272 |g|/SE=9.26 known-miss
  Micro share: liberal/BNC model=0.4386 data=0.1890 |g|/SE=4.90 known-miss
  Mean log SE earnings model=2.4463 data=1.7777 |g|/SE=6.28 TRUSTED
  micro_lo_turn    model=0.5772 data=0.3266 |g|/SE=5.39 TRUSTED
  micro_hi_turn    model=0.5342 data=0.0995 |g|/SE=16.50 TRUSTED
stage 2 (cond S_hat=2.41e+03)...
WEAK ID rcond=3.60e-13 -> ginv
theta_hat (SE; sensitivity):
  gamma_se      1.1466 (SE   0.0062 ; sens  0.33348) 
  gamma_MH     11.0176 (SE   0.0147 ; sens  0.00956) 
  phi           0.7514 (SE   0.0032 ; sens  0.01784) 
  eta_w2        1.8173 (SE   0.0048 ; sens  0.17452) 
  eta_se        1.9631 (SE   0.0007 ; sens  3.01192) 
  S_L         232.6110 (SE   0.0000 ; sens  0.00024) WEAK-ID
  S_H         325.5850 (SE   0.0000 ; sens  0.00028) WEAK-ID
  tau           0.0007 (SE   0.0014 ; sens  0.50248) 
  lambda_L      2.2365 (SE   0.0027 ; sens  0.14106) 
  delta_sel    -0.0024 (SE   0.0016 ; sens  0.96129) 
tau identification: OLD sens 0.036 -> NEW sens 0.5025 ; S_L sens 0.00024 ; S_H sens 0.00028
FINAL overall micro share among SE = 0.533 ; S_L=233 S_H=326 gap=93 (was 210/346/136)
