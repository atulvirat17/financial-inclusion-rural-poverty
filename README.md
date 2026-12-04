# Does Financial Inclusion Reduce Rural Poverty? A Causal Inference Study

**Kunwar Atul Ang** · MA Development Studies, IIT Guwahati · Independent econometric research project

Estimates the causal effect of bank branch expansion on rural household consumption and poverty
in India. It uses the **2005 RBI branch-licensing policy** as a natural experiment, with
**NSS Household Consumer Expenditure surveys: 61st round (2004-05) and 68th round Type 2 (2011-12)**.
Implemented in **R** (fixest) and **Stata** (reghdfe / ivreghdfe). MIT licence.

> **Status (December 2026): work in progress.** The full pipeline is built and tested on simulated data, and the
> cleaning code has been run on the real 2011-12 NSS files. **No real-data results yet:** everything in
> `output/` comes from simulated data. Next: the remaining 2004-05 household files, the district crosswalk
> and RBI branch counts.

---

## 1. Design

From 2005, the RBI steered new branches into *underbanked* districts, meaning districts whose
population per bank branch was above the national average. The NSS surveys bracket the reform.

| Step | Specification | Level |
|---|---|---|
| First stage | `log branches per lakh ~ Underbanked × Post`, district + state×round FE | 2001-Census district × year |
| Reduced form (DiD) | `log real MPCE, poor, poverty gap ~ Underbanked × Post + X`, district + state×round FE | Rural household |
| 2SLS | `log real MPCE ~ log branches per lakh`, instrumented by `Underbanked × Post` | Rural household |
| Multivariate regression | OLS (state×round FE) and district-FE OLS of MPCE on branches | Rural household |

- NSS multipliers are used as weights.
- Standard errors are clustered by district.
- NSS samples new households each round, so **district fixed effects** take the place of household fixed effects.

**Why branches are measured in logs.** Underbanked districts start with few branches. Even faster
*percentage* growth adds fewer branches in levels than well-banked districts add, so a DiD in levels
breaks parallel trends mechanically: on the test data, the levels first stage was negative. Growth
rates (logs) avoid this.

**Preferred specification ("+ trends").** Adds district 2004-05 poverty, SC/ST share and mean log MPCE,
each × Post, plus log(pop per branch / national average) × Post on each side of the cutoff. Together
these absorb catch-up and smooth differences in trends between remote and well-banked districts.

**Comparable consumption.** The 68th round is available online only as **Type 2**. Type 2 records Block 5.2 items
(edible oil, egg/fish/meat, vegetables, fruits, spices, beverages and processed food, pan, tobacco, intoxicants)
over the **last 7 days**; the 61st round used 30 days. Shorter recall raises reported spending, and more so for
poorer households, who are concentrated in underbanked districts, so it could bias the DiD upward. Every other item
uses the same reference period in both rounds: cereals, pulses, milk, sugar, salt, fuel and miscellaneous items
over 30 days; clothing, footwear, education, institutional medical spending and durables over 365 days.
`log_mpce_comp` = MPCE minus the Block 5.2 groups (summed from their subtotal rows, put on a monthly basis) is
measured the same way in both rounds, and is the **preferred consumption outcome**. Reported MPCE is kept alongside.
Poverty in 2011-12 is measured on Type 2 MPCE against the Tendulkar line, so read poverty results with this in mind.

**Robustness:** local DiD near the cutoff (RD logic), baseline traits × Post, running-variable
trends × Post, the combined specification, an unweighted version, and placebo cutoffs at 0.75× and
1.30× the national average.
**Heterogeneity:** SC/ST, landless, agricultural-labour and female-headed households.

## 2. Quick start (runs on synthetic data)

```bash
# R >= 4.2
install.packages(c("data.table", "haven", "fixest", "modelsummary", "ggplot2"))
Rscript R/run_all.R          # whole pipeline + verification, ~15 s
Rscript -e 'source("R/00_config.R"); source("R/08_monte_carlo.R")'   # optional, ~1 min
```
```stata
* Stata 16+; install ftools reghdfe ivreg2 ranktest ivreghdfe estout from SSC
cd "<path>/fin_inclusion_nss"
do stata/master.do
```

**Synthetic results are not findings about India.** The simulation has known true effects built in,
including the traps real data will have: richer districts have more branches, local booms drive both
branches and consumption, remote districts grow more slowly, and district codes change between rounds.

**Single run** (`R/07_verify_synthetic.R`): all 6 checks pass.

**Monte Carlo** (20 simulated datasets, `R/08_monte_carlo.R`; the simulation includes the 7-day recall inflation):

| Estimator | Truth | Mean estimate | 95% CI coverage |
|---|---|---|---|
| First stage (log branches) | 0.200 | 0.194 | 90% |
| OLS | 0.167 | 0.388 | 0% |
| District-FE OLS | 0.167 | 0.259 | 0% |
| 2SLS, basic | 0.167 | 0.096 | 65% |
| 2SLS + trends, reported MPCE | 0.167 | 0.144 | 100% |
| **2SLS + trends, comparable MPCE (preferred)** | 0.167 | **0.166** | 100% |

The **R code was run end to end**. The **Stata do-files mirror it but have not been run** (there was no
Stata licence in the build environment). Run them once on the synthetic data and compare with R.

## 3. Getting the real data

### What has been checked on the real files (December 2026)
The 68th-round Type 2 Stata files (MoSPI release) were run through `02_clean.R`'s round-level code:
59,683 rural households, 615 district codes, all variable names found, head-of-household traits for all but 7.
Units found and handled in `R/00_config.R`: MPCE stored in paise, land in 1/1000 ha, blank land area for
non-owners set to 0. Food item codes and subtotal rows were read from the files' own labels for both rounds.
Block 5.2 items average about 35% of rural MPCE in 2011-12. **Still needed for the 61st round:** Block 3 Part 1,
Block 3 Part 2 and Block 4 (catalog 108, files F1-F3): the Stata zip downloaded so far has Blocks 1-2/12 and 5-11 only.

### 3a. NSS microdata (free, from MoSPI)
1. Register at **https://microdata.gov.in** and log in.
2. **61st round:** search "Household Consumer Expenditure, July 2004 - June 2005, NSS 61st Round"
   (catalog 108) → *Get Microdata*. You need:
   - Block 3 Part 1 (household characteristics)
   - Block 3 Part 2 (contains MPCE)
   - Block 4 (person records)
3. **68th round:** "Household Consumer Expenditure, NSS 68th Round Sch1.0 **Type 2**" (catalog 126). You need:
   - Block 3 Level 2
   - Block 3 Level 3 (contains MPCE)
   - Block 4 Level 4 (persons)
   - Block 5.1, 5.2, 6 Level 5 (food and fuel items)

   (Type 1, catalog 1, matches the 61st round's recall periods, but the portal lists it as a paid CD-ROM
   request; the code handles Type 2 with the comparable-consumption measure instead.)
   61st round also needs **Block 5** (food items).
4. Save in `data/raw/` with the file names in `R/00_config.R` (or change the names there). MoSPI's names map as:
   `Block_3_Level_2.dta` → `nss68t2_block3_level2.dta`; `Household characteristics - Block 3 - level3 - type2 - 68.dta`
   → `nss68t2_block3_level3.dta`; `Block4_Level4.dta` → `nss68t2_block4_persons.dta`; `Block5_1_5_2_6_ Level 5.dta`
   → `nss68t2_block5_food.dta`; 61st `Block 5_Monthly consumption of food….dta` → `nss61_block5_food.dta`.
5. Check the variable names. The names in the config come from the MoSPI data dictionaries; mark-ups:
   - `MPCE` in the 68th-round file: **VERIFY** that it is MRP-based.
   - The codes for household type, social group and education: **VERIFY** against each round's schedule.

### 3b. Three small files you build (templates in `data/`)
| File | Columns | Source |
|---|---|---|
| `district_branches.csv` | 2001 Census state/district code, population 2001, SCB branches 2005 and 2012, national average, underbanked flag | Census 2001 Primary Census Abstract; RBI district-wise branch statistics (e.g. RBI Statement No. 16, Sept 2005, and the March 2012 equivalent) |
| `nss_district_crosswalk.csv` | round, NSS state code, NSS district code → 2001 Census state/district | Start from `data/nss_district_crosswalk_STARTER.csv`: every NSS district code in both rounds with rural household counts, states pre-filled (NSS state codes follow the 2001 Census numbering); fill `dist01`. 68th district codes carry the state prefix (2105 = Orissa, district 05). Districts created after 2001 map back to their parent. **This is the main manual task.** |
| `poverty_lines_tendulkar.csv` | 2001-Census state code, rural Tendulkar line 2004-05 and 2011-12 | Planning Commission poverty estimates (Tendulkar methodology) |

The ratio of each state's 2011-12 to 2004-05 Tendulkar line is used as its price deflator, so real
MPCE and poverty use one consistent method across both rounds.

Then set `USE_SYNTHETIC <- FALSE` (R) and `global USE_SYNTHETIC 0` (Stata), and run.

## 4. Outputs (`output/`)
| File | Content |
|---|---|
| `table1_summary_stats.csv` | Weighted means by round |
| `table2_baseline_balance.csv` | 2004-05 differences, all districts and near the cutoff |
| `table3_raw_did_means.csv` | Raw 2×2 DiD |
| `table4_first_stage_reduced_form.*` | First stage and reduced form |
| `table5_ols_fe_iv.*` | OLS vs district FE vs 2SLS vs 2SLS + trends |
| `table6_robustness*.csv`, `fig3` | Robustness and placebo checks |
| `table7_heterogeneity.csv`, `fig4` | Subgroup effects |
| `monte_carlo_summary.csv` | Bias and coverage of each estimator |
| `fig1`, `fig2` | DiD means; first stage at the cutoff |

## 5. Limitations
- **Repeated cross-sections, not a panel.** District FE replace household FE, and household-level selection can't be removed.
- **Two time points.** There is no event-study pre-trend test; local DiD, trend controls and placebos are partial substitutes.
- **Exclusion restriction for 2SLS.** The policy may affect consumption through channels other than branch numbers, such as credit terms or which banks entered. The reduced form doesn't rely on this assumption.
- **No household bank-account question in these NSS rounds.** The treatment is access (branches), not account use.
- **District boundaries changed between 2001 and 2011.** Crosswalk errors weaken the first stage.

## 6. Key references
- Burgess, R. & Pande, R. (2005). Do rural banks matter? Evidence from the Indian social banking experiment. *AER* 95(3).
- Young, N. (2015). Banking and growth: Evidence from a regression discontinuity analysis. Working paper, Boston University.
- Cramer, K. F. (2021). Bank presence and health. LSE FMG Discussion Paper; *Review of Finance* (2025).
- Chang & Ravindran (2024). Banking on education. Working paper.
- Angrist, J. & Pischke, J.-S. (2009). *Mostly Harmless Econometrics*.

## 7. Structure
```
R/      00_config 01_simulate_data 02_clean 03_descriptives 04_main_regressions
        05_robustness 06_heterogeneity 07_verify_synthetic 08_monte_carlo run_all
stata/  00_config 01_clean 02_analysis master
data/   raw/ (NSS, not included)  synthetic/  processed/  *_TEMPLATE.csv
output/ tables/ figures/
```
