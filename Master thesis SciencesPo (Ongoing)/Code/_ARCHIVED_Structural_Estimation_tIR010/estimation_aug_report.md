DATA micro share by turnover (thr=17321 annual eur): low=0.3266 high=0.0995 (n_SE=282)
refine warm under W0 (13 moments)...
trusted {m1,m2,m3,m7,m11,micro_lo,micro_hi} misses>2SE = 2
  Solo SE share    model=0.0866 data=0.0917 |g|/SE=0.88 TRUSTED
  Dual share (WW+WSE) model=0.0262 data=0.0250 |g|/SE=0.43 TRUSTED
  Hybrid (WSE) share of dual model=0.2522 data=0.2504 |g|/SE=0.04 TRUSTED
  Var log 2nd-job hours (WW) model=0.0798 data=0.8266 |g|/SE=4.47 known-miss
  Var log SE hours model=0.0034 data=0.3641 |g|/SE=4.74 known-miss
  Mean log SE hours (micro) model=7.7084 data=7.1545 |g|/SE=5.40 known-miss
  Mean log SE hours (reel) model=7.6695 data=7.7515 |g|/SE=1.84 TRUSTED
  Micro share: goods sales model=0.0000 data=0.2080 |g|/SE=3.83 known-miss
  Micro share: services model=0.1130 data=0.2272 |g|/SE=3.08 known-miss
  Micro share: liberal/BNC model=0.1956 data=0.1890 |g|/SE=0.13 known-miss
  Mean log SE earnings model=2.0996 data=1.7777 |g|/SE=3.03 TRUSTED
  micro_lo_turn    model=0.1785 data=0.3266 |g|/SE=3.19 TRUSTED
  micro_hi_turn    model=0.1217 data=0.0995 |g|/SE=0.85 TRUSTED
stage 2 (cond S_hat=2.41e+03)...
WEAK ID rcond=1.21e-21 -> ginv
theta_hat (SE; sensitivity):
  gamma_se      1.4659 (SE   0.0150 ; sens  0.26509) 
  gamma_MH     10.9665 (SE   0.0135 ; sens  0.01074) 
  phi           0.7771 (SE   0.0017 ; sens  0.00655) 
  eta_w2        1.7162 (SE   0.0103 ; sens  0.08214) 
  eta_se        1.9309 (SE   0.0012 ; sens  3.05489) 
  S_L         209.5665 (SE   0.0000 ; sens  0.00028) WEAK-ID
  S_H         345.7029 (SE   0.0000 ; sens  0.00029) WEAK-ID
  tau           0.0651 (SE   0.0029 ; sens  0.06595) 
  lambda_L      2.2495 (SE   0.0022 ; sens  0.15251) 
  delta_sel    -0.6397 (SE   0.0016 ; sens  1.01418) 
tau identification: OLD sens 0.036 -> NEW sens 0.0660 ; S_L sens 0.00028 ; S_H sens 0.00029
