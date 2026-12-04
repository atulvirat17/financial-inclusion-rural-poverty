* =============================================================================
* 01_clean.do — stack NSS 61st and 68th rounds (mirrors R/02_clean.R)
* =============================================================================
capture program drop build_round
program define build_round
    args r
    * --- household part 1 ---
    use "${R`r'_HH1}", clear
    local std hhid state district sector hhsize hhtype socgroup owns_land land weight
    local i = 1
    foreach v of global R`r'_HHVARS {
        local new : word `i' of `std'
        rename `v' `new'
        local ++i
    }
    keep `std'
    tempfile a
    save `a'
    * --- household part 2: MPCE ---
    use "${R`r'_HH2}", clear
    rename ${R`r'_MPCE} mpce
    rename HHID hhid
    keep hhid mpce
    merge 1:1 hhid using `a', keep(match) nogenerate
    save `a', replace
    * --- household head from person file ---
    use "${R`r'_P}", clear
    local pstd hhid relation sex age educ
    local i = 1
    foreach v of global R`r'_PVARS {
        local new : word `i' of `pstd'
        rename `v' `new'
        local ++i
    }
    destring relation sex age educ, replace force
    keep if relation == 1
    bysort hhid: keep if _n == 1
    gen head_female = sex == 2
    rename age head_age
    recode educ (1/4 = 0) (5 = 2) (6 = 5) (7 = 8) (8 = 10) (10 = 12) (11 = 13) (12 = 15) (13 = 17) (else = .), gen(head_educ)
    keep hhid head_female head_age head_educ
    merge 1:1 hhid using `a', keep(using match) nogenerate
    destring state district sector hhsize hhtype socgroup owns_land land weight mpce, replace force
    replace mpce = mpce / ${R`r'_MPCE_DIV}
    replace land = land / ${R`r'_LAND_DIV}
    replace land = 0 if missing(land) & owns_land == 2
    save `a', replace
    * --- 7-day-recall food groups (subtotal rows), as a monthly value ---
    use "${R`r'_FOOD}", clear
    local fstd hhid item value
    local i = 1
    foreach v of global R`r'_FOODVARS {
        local new : word `i' of `fstd'
        rename `v' `new'
        local ++i
    }
    keep hhid item value
    destring item value, replace force
    gen byte keepit = 0
    foreach c of global R`r'_SENS {
        replace keepit = 1 if item == `c'
    }
    keep if keepit
    collapse (sum) sens = value, by(hhid)
    replace sens = sens * 30 / ${R`r'_DAYS}
    merge 1:1 hhid using `a', keep(using match) nogenerate
    replace sens = 0 if missing(sens)
    gen mpce_comp = mpce - sens / hhsize
    gen round = `r'
    gen aglab = hhtype == ${R`r'_AGLAB}
    keep if sector == 1
end

build_round 61
tempfile r61
save `r61'
build_round 68
append using `r61'

gen post     = round == 68
gen sc_st    = inlist(socgroup, 1, 2)
gen landless = land == 0

* --- crosswalk NSS district codes -> 2001 Census districts ---
preserve
import delimited "$CROSSWALK", clear varnames(1)
rename (nss_state nss_district) (state district)
tempfile cw
save `cw'
restore
merge m:1 round state district using `cw', keep(match) nogenerate

* --- district branches and treatment ---
preserve
import delimited "$DISTRICTS", clear varnames(1)
gen ratio    = (pop_2001 / branches_2005) / natl_avg
gen run      = ln(ratio)
gen bpl_2005 = branches_2005 / pop_2001 * 1e5
gen bpl_2012 = branches_2012 / pop_2001 * 1e5
assert underbanked == (ratio > 1) if !missing(ratio)
tempfile dist
save `dist'
restore
merge m:1 state01 dist01 using `dist', keep(match) nogenerate keepusing(underbanked ratio run bpl_2005 bpl_2012)
gen bpl     = cond(round == 61, bpl_2005, bpl_2012)
gen log_bpl = ln(bpl)

* --- Tendulkar lines; real MPCE in 2004-05 rupees ---
preserve
import delimited "$PLINES", clear varnames(1)
tempfile pl
save `pl'
restore
merge m:1 state01 using `pl', keep(match) nogenerate
gen pline      = cond(round == 61, pline_2005, pline_2012)
gen real_mpce  = mpce / (pline / pline_2005)
gen log_mpce   = ln(real_mpce)
gen log_mpce_comp = ln(mpce_comp / (pline / pline_2005))
gen poor       = mpce < pline
gen pov_gap    = max(0, (pline - mpce) / pline)
gen log_hhsize = ln(hhsize)
gen treat_post  = underbanked * post
gen dist_id     = state01 * 1000 + dist01
gen state_round = state01 * 100 + round

egen nmiss = rowmiss(log_mpce log_mpce_comp poor weight $CONTROLS)
drop if nmiss > 0
drop nmiss

* --- district 2004-05 traits and trend terms ---
foreach v in poor sc_st log_mpce {
    gen double wx = `v' * weight if round == 61
    gen double ww = weight if round == 61
    bysort dist_id: egen double s1 = total(wx)
    bysort dist_id: egen double s2 = total(ww)
    gen base_`v' = s1 / s2
    drop wx ww s1 s2
}
rename (base_sc_st base_log_mpce) (base_scst base_logc)
gen post_bpoor  = post * base_poor
gen post_bscst  = post * base_scst
gen post_blogc  = post * base_logc
gen post_run    = post * run
gen post_run_ub = post * run * underbanked
compress
save "$HH", replace

* --- district panel for the first stage ---
keep dist_id state01 dist01 underbanked ratio run bpl_2005 bpl_2012 base_poor base_scst base_logc
bysort dist_id: keep if _n == 1
expand 2
bysort dist_id: gen round = cond(_n == 1, 61, 68)
gen post        = round == 68
gen treat_post  = underbanked * post
gen bpl         = cond(round == 61, bpl_2005, bpl_2012)
gen log_bpl     = ln(bpl)
gen state_round = state01 * 100 + round
gen post_bpoor  = post * base_poor
gen post_bscst  = post * base_scst
gen post_blogc  = post * base_logc
gen post_run    = post * run
gen post_run_ub = post * run * underbanked
save "$DP", replace
