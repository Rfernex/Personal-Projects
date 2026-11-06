=== STABILISED FISCAL === theta_hat_full.json ; fiscal t_IR0=0.100 ; start 2026-07-01 20:03:10

===== PART A: ESTIMATE NODE (S_L=233.3 S_H=325.7), t_IR=0.10 =====
frame ready 0.00h (1603700 rows)
linearity self-check: n_micro_rows=1592975 ; max|rsE_m-(kappa_m+tIR0*(1-a))|=1.310e-01 (expect ~0 => collected rate exactly linear in t_IR)
dTax_A: marginal=-1.489624e+08  gross(R0-R1)=-1.489624e+08  |diff|=5.671e-04 (must agree; ~ -1.49e8)
Arm A OK. dE_A=+0.000208 N=7770
Arm B: Delta_tau=0.0097720  entry_resid=-1.776e-15  (bracket [0.002,0.030], uniroot tol 1e-9)
dTax_B: marginal=-1.067488e+06  gross(R0-RB)=-1.067488e+06  |diff|=2.506e-03
dTax_B sensitivity to Delta_tau (marginal, oB re-solved at dtau+delta):
   dtau -1e-05 -> dTax_B=-9.986409e+05
   dtau -1e-06 -> dTax_B=-1.024870e+06
   dtau +1e-06 -> dTax_B=-1.066135e+06
   dtau +1e-05 -> dTax_B=-1.081727e+06
channels (na.rm fixed): chA(wage)=8.0674e+07  chB(W->SE switch)=-1.3117e+08  chC(scale-up)=-9.8462e+07 ; A+B+C=-1.4896e+08 vs dTax_A=-1.4896e+08

--- SIGN CONVENTION (dTax = R0 - R1) ---
Arm A: R0=3.319998e+11  R1=3.321488e+11  dTax_A=R0-R1=-1.489624e+08
  => R1 > R0 ; the M-reform RAISES (collects more) revenue by 1.490e+08 euros at t_IR=0.10
Arm B: R0=3.319998e+11  RB=3.320009e+11  dTax_B=R0-RB=-1.067488e+06 => tau-subsidy RAISES revenue by 1.067e+06
CPIE_A=-19170.77 CPIE_B=-137.38 ratio=139.5448

===== PART B: FIXED-COST BAND, t_IR=0.10 (stabilised dTax_B + ratio) =====
-- S=(100,250) solving at 0.75h --
S=(100,250)    dTax_B=-9.1156e+06 (sign -) dtau=0.011356 resid=-1.6e-15 | dTax_A=-2.5416e+08 ratio=27.881
-- S=(195,360) solving at 1.37h --
S=(195,360)    dTax_B=-1.0125e+07 (sign -) dtau=0.011199 resid=6.9e-13 | dTax_A=-2.7151e+08 ratio=26.816
-- S=(300,450) solving at 1.98h --
S=(300,450)    dTax_B=-6.1610e+06 (sign -) dtau=0.010478 resid=5.3e-12 | dTax_A=-2.3877e+08 ratio=38.755
-- S=(400,550) solving at 3.42h --
S=(400,550)    dTax_B=-6.0539e+06 (sign -) dtau=0.010051 resid=-5.8e-12 | dTax_A=-2.3244e+08 ratio=38.394
BAND dTax_B range=[-1.012e+07, -6.054e+06] ; all same sign=TRUE
BAND ratio range=[26.816, 38.755]

===== PART C: t_IR SWEEP {0.05,0.10,0.15,0.20} (estimate node, solve fixed) =====
t_IR=0.05  dTax_A=-2.87450e+07  dTax_B=+1.13069e+07  ratio=-2.5423
t_IR=0.10  dTax_A=-1.48962e+08  dTax_B=-1.06749e+06  ratio=+139.5448
t_IR=0.15  dTax_A=-2.69180e+08  dTax_B=-1.34418e+07  ratio=+20.0255
t_IR=0.20  dTax_A=-3.89397e+08  dTax_B=-2.58162e+07  ratio=+15.0834
t_IR-sweep ratio sign stable=FALSE (signs: -1,1,1,1)

===== PART D: sigma_cost BAND {0.05,0.07,0.09}, estimate node, t_IR=0.10 =====
-- sigma_cost=0.05 building frame + solving at 9.58h --
