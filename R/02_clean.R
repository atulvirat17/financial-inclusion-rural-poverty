# =============================================================================
# 02_clean.R — stack the two NSS rounds into one rural household file, and
#              build the district x round branch panel
# =============================================================================
# Outputs:
#   data/processed/analysis_hh.rds/.dta    rural households, 2004-05 + 2011-12
#   data/processed/district_panel.rds/.dta 2001-Census districts x {2005, 2012}
# =============================================================================
source("R/00_config.R")

pick <- function(dt, map, file) {
  miss <- setdiff(map, names(dt))
  if (length(miss)) stop("In ", file, ": variables not found: ", paste(miss, collapse = ", "),
                         "\n  -> fix HH_VARS / PERSON_VARS in R/00_config.R")
  out <- dt[, ..map]; setnames(out, map, names(map)); out
}
num <- function(x) suppressWarnings(as.numeric(zap_labels(x)))

build_round <- function(r) {
  key  <- paste0("r", r)
  hmap <- HH_VARS[[key]]
  # household files: each holds part of the map; merge on hhid
  parts <- lapply(FILES[[key]]$hh, function(f) {
    d <- read_any(f); have <- hmap[hmap %in% names(d) | names(hmap) == "hhid"]
    pick(d, have, f)
  })
  hh <- Reduce(function(a, b) merge(a, b[, c("hhid", setdiff(names(b), names(a))), with = FALSE],
                                    by = "hhid"), parts)
  miss <- setdiff(names(hmap), names(hh))
  if (length(miss)) stop("Round ", r, ": could not find ", paste(miss, collapse = ", "))
  hh[, hhid := as.character(hhid)]
  for (v in setdiff(names(hh), "hhid")) set(hh, j = v, value = num(hh[[v]]))
  hh[, `:=`(mpce = mpce / SCALE[[key]][["mpce"]], land = land / SCALE[[key]][["land"]])]
  hh[is.na(land) & owns_land == NO_LAND_CODE, land := 0]   # non-owners have no area recorded

  # household head from the person file
  p <- pick(read_any(FILES[[key]]$person), PERSON_VARS[[key]], FILES[[key]]$person)
  p[, hhid := as.character(hhid)]
  for (v in setdiff(names(p), "hhid")) set(p, j = v, value = num(p[[v]]))
  head <- p[relation == HEAD_CODE, .SD[1], by = hhid][
    , .(hhid, head_female = as.integer(sex == FEMALE_CODE), head_age = age,
        head_educ = unname(EDUC_YEARS[as.character(educ)]))]
  hh <- merge(hh, head, by = "hhid", all.x = TRUE)

  # Block 5.2 food items (7-day recall in 68th Type 2, 30-day in 61st), monthly
  f <- pick(read_any(FOOD_FILES[[key]]), FOOD_VARS[[key]], FOOD_FILES[[key]])
  f[, `:=`(hhid = as.character(hhid), item = num(item), value = num(value))]
  sens <- f[item %in% SENS_SUBTOTALS[[key]],
            .(sens_month = sum(value, na.rm = TRUE) * 30 / RECALL_DAYS[[key]]), by = hhid]
  hh <- merge(hh, sens, by = "hhid", all.x = TRUE)
  hh[is.na(sens_month), sens_month := 0]
  hh[, mpce_comp := mpce - sens_month / hhsize]   # consumption measured the same way in both rounds

  hh[, `:=`(round = r, post = as.integer(r == 68),
            sc_st = as.integer(socgroup %in% SCST_CODES),
            aglab = as.integer(hhtype %in% AGLAB_CODES[[key]]),
            landless = as.integer(land == 0))]
  hh[sector == RURAL_CODE]
}

hh <- rbind(build_round(61), build_round(68), fill = TRUE)
# Sanity check on units: rural household-weighted mean MPCE (nominal Rs) by round
print(hh[, .(households = .N, mean_mpce_Rs = round(weighted.mean(mpce, weight, na.rm = TRUE)),
             share_7day_items = round(weighted.mean(sens_month / hhsize / mpce, weight, na.rm = TRUE), 3)), by = round])
n0 <- nrow(hh)

# ---- Map NSS district codes to 2001 Census districts -----------------------
cw <- fread(CROSSWALK_FILE)
hh <- merge(hh, cw[, .(round, state = nss_state, district = nss_district, state01, dist01)],
            by = c("round", "state", "district"), all.x = TRUE)
cat(sprintf("Rural households without a crosswalk match: %d of %d (dropped)\n",
            sum(is.na(hh$dist01)), n0))
hh <- hh[!is.na(dist01)]

# ---- District treatment and branches ----------------------------------------
d <- fread(DISTRICT_FILE)
d[, ratio := (pop_2001 / branches_2005) / natl_avg]
d[, run := log(ratio)]
stopifnot(all(d$underbanked == as.integer(d$ratio > 1), na.rm = TRUE))
d[, `:=`(bpl_2005 = branches_2005 / pop_2001 * 1e5, bpl_2012 = branches_2012 / pop_2001 * 1e5)]
hh <- merge(hh, d[, .(state01, dist01, underbanked, ratio, run, bpl_2005, bpl_2012)],
            by = c("state01", "dist01"))
hh[, bpl := ifelse(round == 61, bpl_2005, bpl_2012)]   # branches per lakh people, survey year
hh[, log_bpl := log(bpl)]   # logs: growth rates, comparable across low- and high-branch districts

# ---- Real consumption and poverty (Tendulkar lines) -------------------------
# The ratio of a state's 2011-12 to 2004-05 Tendulkar line is used as its price
# deflator, so real MPCE and the poverty line move together.
pl <- fread(PLINE_FILE)
hh <- merge(hh, pl, by.x = "state01", by.y = "state01")
hh[, pline := ifelse(round == 61, pline_2005, pline_2012)]
hh[, real_mpce := mpce / (pline / pline_2005)]        # 2004-05 rupees
hh[, log_mpce := log(real_mpce)]
hh[, log_mpce_comp := log(mpce_comp / (pline / pline_2005))]   # comparable-recall consumption
hh[, poor := as.integer(mpce < pline)]
hh[, pov_gap := pmax(0, (pline - mpce) / pline)]
hh[, log_hhsize := log(hhsize)]
hh[, `:=`(treat_post = underbanked * post,
          dist_id = state01 * 1000 + dist01,
          state_round = state01 * 100 + round)]

need <- c("log_mpce", "poor", "weight", CONTROLS)
hh <- hh[complete.cases(hh[, ..need]) & is.finite(log_mpce) & is.finite(log_mpce_comp)]

# District 2004-05 traits for robustness (baseline characteristics x Post)
base <- hh[round == 61, .(base_poor = weighted.mean(poor, weight),
                          base_scst = weighted.mean(sc_st, weight),
                          base_logc = weighted.mean(log_mpce, weight)), by = dist_id]
hh <- merge(hh, base, by = "dist_id", all.x = TRUE)
# Terms for the robustness / preferred specifications
add_terms <- function(x) x[, `:=`(post_run = post * run, post_run_ub = post * run * underbanked,
                                  post_bpoor = post * base_poor, post_bscst = post * base_scst,
                                  post_blogc = post * base_logc)]
add_terms(hh)
setorder(hh, round, dist_id, hhid)

# ---- District panel for the first stage --------------------------------------
dp <- rbind(d[, .(state01, dist01, round = 61L, branches = branches_2005, bpl = bpl_2005,
                  underbanked, ratio, run, pop_2001)],
            d[, .(state01, dist01, round = 68L, branches = branches_2012, bpl = bpl_2012,
                  underbanked, ratio, run, pop_2001)])
dp[, `:=`(post = as.integer(round == 68), treat_post = underbanked * as.integer(round == 68),
          log_branches = log(branches), log_bpl = log(bpl), dist_id = state01 * 1000 + dist01,
          state_round = state01 * 100 + round)]
dp <- dp[dist_id %in% hh$dist_id]
dp <- merge(dp, base, by = "dist_id")
add_terms(dp)

saveRDS(hh, PROCESSED_RDS); write_dta(hh, PROCESSED_DTA)
saveRDS(dp, DISTPANEL_RDS); write_dta(dp, DISTPANEL_DTA)
cat(sprintf("Analysis file: %d rural households (%d in 2004-05, %d in 2011-12), %d districts (%d underbanked)\n",
            nrow(hh), sum(hh$round == 61), sum(hh$round == 68), uniqueN(hh$dist_id),
            uniqueN(hh[underbanked == 1, dist_id])))
