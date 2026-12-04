# =============================================================================
# 00_config.R — paths, switches, NSS variable maps and code harmonisation
# Project: Does Financial Inclusion Reduce Rural Poverty? A Causal Inference Study
# Data: NSS Household Consumer Expenditure, 61st round (2004-05) and
#       68th round Type 2 (2011-12), from microdata.gov.in (MoSPI)
# =============================================================================
# Run every script from the project root (the folder that contains R/ and stata/).

USE_SYNTHETIC <- TRUE   # TRUE = simulated test data; FALSE = real NSS files in data/raw/

# ---- 1. File paths -------------------------------------------------------------
# Export each NSS data file to Stata (.dta) — or .csv; both are read — and name
# them as below (or change the names here).
if (USE_SYNTHETIC) {
  RAW <- "data/synthetic"
} else {
  RAW <- "data/raw"
}
FILES <- list(
  r61 = list(hh   = c(file.path(RAW, "nss61_block3_part1.dta"),   # F1 Block 3 Part 1
                      file.path(RAW, "nss61_block3_part2.dta")),  # F2 Block 3 Part 2 (MPCE)
             person = file.path(RAW, "nss61_block4_persons.dta")), # F3 Block 4
  r68 = list(hh   = c(file.path(RAW, "nss68t2_block3_level2.dta"), # Type 2 (catalog 126), F48
                      file.path(RAW, "nss68t2_block3_level3.dta")),# Type 2, F49 (MPCE)
             person = file.path(RAW, "nss68t2_block4_persons.dta")) # Type 2, F50
)
# Food item files, used to build consumption that is comparable across rounds
FOOD_FILES <- list(r61 = file.path(RAW, "nss61_block5_food.dta"),    # catalog 108, F4
                   r68 = file.path(RAW, "nss68t2_block5_food.dta"))  # catalog 126, F51
CROSSWALK_FILE <- file.path(if (USE_SYNTHETIC) RAW else "data", "nss_district_crosswalk.csv")
DISTRICT_FILE  <- file.path(if (USE_SYNTHETIC) RAW else "data", "district_branches.csv")
PLINE_FILE     <- file.path(if (USE_SYNTHETIC) RAW else "data", "poverty_lines_tendulkar.csv")

PROCESSED_RDS  <- "data/processed/analysis_hh.rds"
PROCESSED_DTA  <- "data/processed/analysis_hh.dta"
DISTPANEL_RDS  <- "data/processed/district_panel.rds"
DISTPANEL_DTA  <- "data/processed/district_panel.dta"
TAB_DIR <- "output/tables"; FIG_DIR <- "output/figures"

# ---- 2. Variable maps:  analysis name = NSS name ----------------------------
# Names taken from the MoSPI microdata data dictionaries (catalog 108 = 61st
# round; catalog 126 = 68th round Type 2). Checked against the real 68th-round files.
HH_VARS <- list(
  r61 = c(hhid = "HHID", state = "State", district = "District", sector = "Sector",
          hhsize = "B3_q1", hhtype = "B3_q4", socgroup = "B3_q6", owns_land = "B3_q7", land = "B3_q9",
          weight = "Wgt_Combined",
          mpce = "B3_q29"),      # MPCE, 365-day recall for infrequent items (MRP)
  r68 = c(hhid = "HHID", state = "State_code", district = "District_Code", sector = "Sector",
          hhsize = "hh_size", hhtype = "HH_Type", socgroup = "Social_Group", owns_land = "Whether_Land_Owned", land = "Land_Owned",
          weight = "Combined_Multiplier",
          mpce = "MPCE")         # Type 2: MMRP (7-day recall for Block 5.2 items)
)
FOOD_VARS <- list(
  r61 = c(hhid = "HHID", item = "B5_q1", value = "B5_q6"),   # value: last 30 days
  r68 = c(hhid = "HHID", item = "Item_Code", value = "Total_Consumption_Value") # value: 30 or 7 days
)
PERSON_VARS <- list(
  r61 = c(hhid = "HHID", relation = "B4_q3", sex = "B4_q4", age = "B4_q5", educ = "B4_q7"),
  r68 = c(hhid = "HHID", relation = "Relation", sex = "Sex", age = "Age", educ = "Education")
)

# ---- 3. Code harmonisation (VERIFY against each round's schedule/codebook) --
RURAL_CODE  <- 1        # Sector: 1 = rural, 2 = urban
HEAD_CODE   <- 1        # Relation to head: 1 = self (head)
FEMALE_CODE <- 2        # Sex: 1 = male, 2 = female
SCST_CODES  <- c(1, 2)  # Social group: 1 = ST, 2 = SC, 3 = OBC, 9 = others
AGLAB_CODES <- list(r61 = 2,   # 61st rural hh type: 2 = agricultural labour
                    r68 = 4)   # 68th rural hh type: 4 = casual labour in agriculture
# General education code -> approximate years of schooling
EDUC_YEARS <- c(`1` = 0, `2` = 0, `3` = 0, `4` = 0, `5` = 2, `6` = 5, `7` = 8,
                `8` = 10, `10` = 12, `11` = 13, `12` = 15, `13` = 17)

# ---- 3a. Units as stored in the MoSPI Stata files ---------------------------
# 68th Type 2 (checked on the real files): MPCE in paise (labelled "Rs. 0.00";
# rural median 146,414 -> Rs 1,464) and land in 1/1000 ha (median 56 -> 0.056 ha).
# 61st: VERIFY when Block 3 is in hand (02_clean.R prints mean MPCE per round).
SCALE <- list(r61 = c(mpce = 1, land = 1), r68 = c(mpce = 100, land = 1000))
NO_LAND_CODE <- 2       # "Whether owns any land?": 1 = yes, 2 = no (land area then blank)

# ---- 3b. Recall-period harmonisation ---------------------------------------
# 68th Type 2 records Block 5.2 items (edible oil, egg/fish/meat, vegetables,
# fruits, spices, beverages and processed food, pan, tobacco, intoxicants) over
# the LAST 7 DAYS; the 61st round used 30 days. All other items use the same
# reference period in both rounds (30 days, or 365 days for clothing, footwear,
# education, institutional medical and durables). "Comparable" consumption =
# MPCE minus the Block 5.2 items, converted to a monthly value.
# Subtotal ("s.t.") rows of those groups, checked against the item labels in
# the MoSPI Stata files (codes differ between rounds):
#   61st: edible oil 179, egg/fish/meat 189, vegetables 229, fresh fruit 249,
#         dry fruit 259, spices 289, beverages & processed food 309, pan 319,
#         tobacco 329, intoxicants 339   (139 and 279 are single items, not subtotals)
#   68th: edible oil 189, egg/fish/meat 199, vegetables 219, fresh fruit 239,
#         dry fruit 249, spices 269, beverages 279, served processed food 289,
#         packaged processed food 299, pan 309, tobacco 319, intoxicants 329
#         (330-349 = fuel and light, Block 6: 30 days in both rounds)
SENS_SUBTOTALS <- list(r61 = c(179, 189, 229, 249, 259, 289, 309, 319, 329, 339),
                       r68 = c(189, 199, 219, 239, 249, 269, 279, 289, 299, 309, 319, 329))
RECALL_DAYS <- c(r61 = 30, r68 = 7)    # reference period of those items' values

# ---- 4. Analysis settings ------------------------------------------------------
CONTROLS      <- c("log_hhsize", "head_educ", "head_female", "head_age", "land", "sc_st")
RD_BANDWIDTHS <- c(0.50, 0.30, 0.20)   # |log(pop-per-branch / national avg)| windows
PLACEBO_CUTS  <- c(0.75, 1.30)
if (!exists("SEED")) SEED <- 20261204   # Monte Carlo (08) sets its own

for (d in c(TAB_DIR, FIG_DIR, "data/processed")) dir.create(d, recursive = TRUE, showWarnings = FALSE)
suppressPackageStartupMessages({
  library(data.table); library(haven); library(fixest); library(modelsummary); library(ggplot2)
})
options(modelsummary_format_numeric_latex = "plain")

read_any <- function(f) {
  if (grepl("\\.dta$", f)) as.data.table(read_dta(f)) else fread(f)
}
