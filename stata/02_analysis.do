* =============================================================================
* 02_analysis.do — first stage, reduced form, OLS vs 2SLS, robustness
*                  (mirrors R/04 and R/05)
* =============================================================================

* ---- First stage (district panel) -------------------------------------------
use "$DP", clear
eststo clear
eststo fs1: reghdfe log_bpl treat_post, absorb(dist_id state_round) vce(cluster dist_id)
eststo fs2: reghdfe log_bpl treat_post $TRENDS, absorb(dist_id state_round) vce(cluster dist_id)
esttab fs1 fs2 using "$TAB/stata_first_stage.rtf", replace keep(treat_post) b(4) se(4) ///
    star(* 0.10 ** 0.05 *** 0.01) mtitles("Basic" "+ trends") ///
    title("First stage: log branches per lakh on Underbanked x Post")

* ---- Reduced form and 2SLS (households) ------------------------------------------
use "$HH", clear
eststo clear
foreach y in log_mpce log_mpce_comp poor pov_gap {
    eststo rf_`y': reghdfe `y' treat_post $CONTROLS [pw = weight], absorb(dist_id state_round) vce(cluster dist_id)
}
esttab rf_* using "$TAB/stata_reduced_form.rtf", replace keep(treat_post) b(4) se(4) ///
    star(* 0.10 ** 0.05 *** 0.01) title("DiD reduced form: Underbanked x Post")

eststo clear
eststo ols: reghdfe log_mpce log_bpl $CONTROLS [pw = weight], absorb(state_round) vce(cluster dist_id)
eststo fe:  reghdfe log_mpce log_bpl $CONTROLS [pw = weight], absorb(dist_id state_round) vce(cluster dist_id)
eststo iv:  ivreghdfe log_mpce $CONTROLS (log_bpl = treat_post) [pw = weight], absorb(dist_id state_round) cluster(dist_id)
estadd scalar kpF = e(widstat)
eststo ivt: ivreghdfe log_mpce $CONTROLS $TRENDS (log_bpl = treat_post) [pw = weight], absorb(dist_id state_round) cluster(dist_id)
estadd scalar kpF = e(widstat)
eststo ivc: ivreghdfe log_mpce_comp $CONTROLS $TRENDS (log_bpl = treat_post) [pw = weight], absorb(dist_id state_round) cluster(dist_id)
estadd scalar kpF = e(widstat)
eststo ivp: ivreghdfe poor $CONTROLS $TRENDS (log_bpl = treat_post) [pw = weight], absorb(dist_id state_round) cluster(dist_id)
estadd scalar kpF = e(widstat)
esttab ols fe iv ivt ivc ivp using "$TAB/stata_ols_fe_iv.rtf", replace keep(log_bpl) b(4) se(4) ///
    star(* 0.10 ** 0.05 *** 0.01) stats(N kpF, labels("Observations" "Kleibergen-Paap F")) ///
    mtitles("OLS" "District FE" "2SLS" "2SLS + trends" "2SLS + trends: comparable" "2SLS + trends: Poor") ///
    title("Elasticity of MPCE to bank branches: OLS vs causal estimates")
esttab ols fe iv ivt ivc ivp, keep(log_bpl) b(4) se(4) stats(N kpF)

* ---- Robustness: local DiD and placebo cutoffs (reduced form, log MPCE) ----
foreach h of global BANDWIDTHS {
    display _n "Local DiD, |log ratio| <= `h'"
    reghdfe log_mpce treat_post $CONTROLS [pw = weight] if abs(run) <= `h', absorb(dist_id state_round) vce(cluster dist_id)
}
display _n "Combined: trends x Post"
reghdfe log_mpce treat_post $CONTROLS $TRENDS [pw = weight], absorb(dist_id state_round) vce(cluster dist_id)
foreach c of global PLACEBO_CUTS {
    preserve
    if `c' < 1 keep if ratio < 1
    else       keep if ratio > 1
    replace treat_post = (ratio > `c') * post
    display _n "PLACEBO cutoff at `c'"
    reghdfe log_mpce treat_post $CONTROLS [pw = weight], absorb(dist_id state_round) vce(cluster dist_id)
    restore
}
