=== STEP 5: fiscal t_IR sweep === baseline fiscal t_IR=0.100 ; theta from theta_hat_full.json (GMM at structural t_IR=0.10)
grid: fiscal t_IR in {0.05, 0.10, 0.15, 0.20} ; SOLVE held fixed (structural rho at 0.10); ONLY revenue accounting varies, symmetric both sides.
frame ready at 0.00h (full sample 1603700 rows)
sanity: max|rsE_m - (kappa_m+tIR0*(1-a))| over micro-class rows = -Inf (should be ~0 => linear-in-tIR exact)

--- solving Arm A (baseline cap + reformed cap) and Arm B (tau-subsidy) once, 0.00h ---
Arm A: Delta_E_A=+0.00021 N_A=7770
Arm B: Delta_tau=0.00977 Delta_E_B=+0.00021 (match err 5.22e-10) N_B=7770

=== FISCAL t_IR SWEEP (solve fixed; revenue recomputed) ===
t_IR     |       dTax_A       dTax_B |   W->SE(chB)   tot sign |   CPIE A/B
0.05     |   -2.874e+07    3.598e+07 |           NA   - (loss) |     -0.799
0.10     |   -1.490e+08    2.730e+07 |           NA   - (loss) |     -5.456
0.15     |   -2.692e+08    1.862e+07 |           NA   - (loss) |    -14.456
0.20     |   -3.894e+08    9.940e+06 |           NA   - (loss) |    -39.174
