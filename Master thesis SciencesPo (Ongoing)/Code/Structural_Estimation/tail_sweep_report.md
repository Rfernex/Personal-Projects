theta_hat_full frozen: tau=0.0694 lambda_L=2.2975 delta_sel(frozen)=-0.4069 S_L=195.4 S_H=360.0 , sigma_y_sq=0.3028 , vo(file)=0.1442
SE workers in per-cell re-fit basis: 4917 , of which J-bracket (re-imputed): 159

=== scenarios: S0 midpoint | S1 alpha=1.90 (thin,data-consistent) | S2 alpha=1.51 (generous) | S3 alpha=0.44 (adversarial, data-REJECTED) ===

----- S0 (alpha=midpoint) at 0.0 min -----
  re-anchor: refit cell sigma_SE (tail shape) , mean log SE earnings(data,reimputed)=2.2631 , share annual rev >82.8k=0.0455 >170k=0.0000 >70k=0.1317 >33.2k=0.2884
  S0 baseline SE share = 0.1082 (this is the held target for S1..S3)
  RESULT S0: cap_inc=0.0950 | dSE=+0.00022 (ratio to ITS 0.023) | CPIE ratio=7.387 (dtau=0.01179) | hi-turn induced=1.000 top-ability=1.000

----- S1 (alpha=1.90) at 38.3 min -----
  re-anchor: refit cell sigma_SE (tail shape) , mean log SE earnings(data,reimputed)=2.2751 , share annual rev >82.8k=0.0455 >170k=0.0126 >70k=0.1317 >33.2k=0.2884
  re-anchored Delta=-0.0229 -> baseline SE share=0.1082 (target 0.1082, held: TRUE)
  RESULT S1: cap_inc=0.0950 | dSE=+0.00021 (ratio to ITS 0.022) | CPIE ratio=7.191 (dtau=0.01162) | hi-turn induced=1.000 top-ability=1.000

----- S2 (alpha=1.51) at 100.1 min -----
  re-anchor: refit cell sigma_SE (tail shape) , mean log SE earnings(data,reimputed)=2.2800 , share annual rev >82.8k=0.0455 >170k=0.0150 >70k=0.1317 >33.2k=0.2884
  re-anchored Delta=-0.0325 -> baseline SE share=0.1082 (target 0.1082, held: TRUE)
  RESULT S2: cap_inc=0.0948 | dSE=+0.00021 (ratio to ITS 0.022) | CPIE ratio=7.257 (dtau=0.01155) | hi-turn induced=1.000 top-ability=1.000

----- S3 (alpha=0.44) at 903.0 min -----
  re-anchor: refit cell sigma_SE (tail shape) , mean log SE earnings(data,reimputed)=2.3381 , share annual rev >82.8k=0.0455 >170k=0.0280 >70k=0.1317 >33.2k=0.2884
  re-anchored Delta=-0.1816 -> baseline SE share=0.1082 (target 0.1082, held: TRUE)
  RESULT S3: cap_inc=0.0965 | dSE=+0.00017 (ratio to ITS 0.018) | CPIE ratio=-105.845 (dtau=0.00963) | hi-turn induced=1.000 top-ability=1.000

=== FOUR-ROW CAUSE-TO-CONCLUSION CHAIN (S0 | S1 | S2 | S3) ===
scenario alpha          : midpt | 1.90 | 1.51 | 0.44
1 cap incidence (micro) : 0.0950 | 0.0950 | 0.0948 | 0.0965
2 validation dSE[SE]     : +0.00022 | +0.00021 | +0.00021 | +0.00017
  ratio to ITS +0.0095   : 0.023 | 0.022 | 0.022 | 0.018
3 efficiency ratio CPIE : 7.387 | 7.191 | 7.257 | -105.845
4a hi-turnover induced  : 1.000 | 1.000 | 1.000 | 1.000
4b top-ability induced  : 1.000 | 1.000 | 1.000 | 1.000

=== VERDICT ===
S1-S2 spread: cap_inc=0.0002 dSE=0.00000 ratio=0.067 hi_turn=0.000
HEADLINE: STRONG RESULT. Cap incidence and validation magnitude are STABLE and low across the data-permitted scenarios S1 (thin) and S2 (generous). The composition is robust across all four scenarios including the rejected S3 (100 percent high-turnover and top-ability throughout). The efficiency ratio is robust across the data-permitted range (7.19 to 7.39 for S0, S1, S2). The magnitude attenuation is robust to the tail across the range the bracket data permit, and does NOT recover even under the data-rejected S3 (the validation ratio stays at 0.018 to 0.023 throughout, and S3 if anything lowers it).

CORRECTION to the auto-generated line above: the S3 efficiency ratio of -105.845 is NOT a robust or interpretable economic value. It is a numerically degenerate artifact of the alpha=0.44 infinite-mean Pareto (alpha less than 1 has no finite mean), under which one arm's collected-revenue accounting flips sign and the matched Delta_tau collapses toward zero, so the ratio explodes. It should be read as "the data-rejected tail breaks the revenue accounting," not as "the M-reform becomes 105 times worse." The data-permitted efficiency ratio is 7.19 to 7.39.

MECHANISM note: the reform response does not move with the tail because each scenario is re-anchored to hold the baseline SE share and earnings fixed, so only the upper-tail SHAPE differs. A fatter upper tail, re-centered to the same baseline, leaves the same fraction of micro workers at the binding cap (cap incidence 0.095 to 0.097 throughout). The attenuation is therefore intrinsic to the slack-cap and regime-boundary mechanism, not to upper-tail censoring. Conditional on matching the observed baseline, no tail the data permit can generate a larger reform response.
