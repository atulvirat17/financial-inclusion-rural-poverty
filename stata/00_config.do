* =============================================================================
* 00_config.do — paths and NSS variable names (mirrors R/00_config.R)
* Stata 16+.  One-time installs:
*   ssc install ftools
*   ssc install reghdfe
*   ssc install ivreg2
*   ssc install ranktest
*   ssc install ivreghdfe
*   ssc install estout
* Set the working directory to the project root first:
*   cd "<path>/fin_inclusion_nss"
* =============================================================================
global USE_SYNTHETIC 1

if $USE_SYNTHETIC == 1 global RAW "data/synthetic"
else                   global RAW "data/raw"
if $USE_SYNTHETIC == 1 global AUX "data/synthetic"
else                   global AUX "data"

* 61st round (2004-05): Block 3 part 1, Block 3 part 2 (MPCE), Block 4 persons
global R61_HH1 "$RAW/nss61_block3_part1.dta"
global R61_HH2 "$RAW/nss61_block3_part2.dta"
global R61_P   "$RAW/nss61_block4_persons.dta"
* 68th round Type 2 (2011-12): Block 3 level 2, level 3 (MPCE), Block 4 persons
global R68_HH1 "$RAW/nss68t2_block3_level2.dta"
global R68_HH2 "$RAW/nss68t2_block3_level3.dta"
global R68_P   "$RAW/nss68t2_block4_persons.dta"
* Food item files (for consumption comparable across recall periods)
global R61_FOOD "$RAW/nss61_block5_food.dta"
global R68_FOOD "$RAW/nss68t2_block5_food.dta"

global CROSSWALK "$AUX/nss_district_crosswalk.csv"
global DISTRICTS "$AUX/district_branches.csv"
global PLINES    "$AUX/poverty_lines_tendulkar.csv"

global HH    "data/processed/analysis_hh_stata.dta"
global DP    "data/processed/district_panel_stata.dta"
global TAB   "output/tables"
capture mkdir "data/processed"
capture mkdir "output"
capture mkdir "$TAB"

* Variable names, in the order: hhid state district sector hhsize hhtype socgroup owns_land land weight
global R61_HHVARS "HHID State District Sector B3_q1 B3_q4 B3_q6 B3_q7 B3_q9 Wgt_Combined"
global R68_HHVARS "HHID State_code District_Code Sector hh_size HH_Type Social_Group Whether_Land_Owned Land_Owned Combined_Multiplier"
* Units as stored: 68th MPCE in paise, land in 1/1000 ha (61st: VERIFY)
global R61_MPCE_DIV 1
global R61_LAND_DIV 1
global R68_MPCE_DIV 100
global R68_LAND_DIV 1000
* Food files: item code and value variables; subtotal codes of the groups that
* Type 2 records over 7 days (see R/00_config.R for the full list)
global R61_FOODVARS "HHID B5_q1 B5_q6"
global R68_FOODVARS "HHID Item_Code Total_Consumption_Value"
global R61_SENS "179 189 229 249 259 289 309 319 329 339"
global R68_SENS "189 199 219 239 249 269 279 289 299 309 319 329"
global R61_DAYS 30
global R68_DAYS 7
global R61_MPCE   "B3_q29"
global R68_MPCE   "MPCE"
* person file: hhid relation sex age education
global R61_PVARS  "HHID B4_q3 B4_q4 B4_q5 B4_q7"
global R68_PVARS  "HHID Relation Sex Age Education"
global R61_AGLAB  2
global R68_AGLAB  4

global CONTROLS "log_hhsize head_educ head_female head_age land sc_st"
global TRENDS   "post_bpoor post_bscst post_blogc post_run post_run_ub"
global BANDWIDTHS "0.50 0.30 0.20"
global PLACEBO_CUTS "0.75 1.30"
