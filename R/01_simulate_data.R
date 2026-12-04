# =============================================================================
# 01_simulate_data.R — synthetic NSS-shaped data for TESTING the pipeline
# =============================================================================
# !! Simulated. Nothing estimated on these data is a finding about India.
# Files mimic the MoSPI layout (same variable names as the real files):
#   nss61_block3_part1/part2/block4_persons.dta  (2004-05)
#   nss68t2_block3_level2/level3/block4_persons.dta (2011-12, Type 2)
#   nss61_block5_food.dta, nss68t2_block5_food.dta (food items)
#   nss_district_crosswalk.csv  — NSS district codes -> 2001 Census districts
#   district_branches.csv       — RBI branches 2005 and 2012, population 2001
#   poverty_lines_tendulkar.csv — state rural lines, both years
#
# Built-in truths:
#   * a 1% rise in branches per lakh people raises MPCE by BETA % (elasticity;
#     x1.5 for agricultural labour households)
#   * the 2005 policy speeds branch growth in underbanked districts
#   * richer districts have more branches (cross-sectional OLS biased up)
#   * local booms raise both branch growth and consumption (district-FE OLS biased up)
#   * remote districts grow a little slower anyway (a smooth trend in the
#     running variable that the basic DiD picks up)
#   * 68th round district codes differ from 61st (splits + renumbering)
#   * 2011-12 (Type 2) records Block 5.2 food items over 7 days, which inflates
#     their reported value, MORE for poorer households (as in real data)
# =============================================================================
source("R/00_config.R")
set.seed(SEED)
dir.create("data/synthetic", recursive = TRUE, showWarnings = FALSE)

BETA <- 0.15; n_states <- 25; d_per_state <- 16; n_rural <- 60; n_urban <- 15
natl_avg <- 15000

# ---- Districts (2001 Census geography) -------------------------------------
dist <- CJ(state01 = 1:n_states, dist01 = 1:d_per_state)
dist[, pop_2001 := round(exp(rnorm(.N, 14.2, 0.5)))]
dist[, ratio0 := exp(rnorm(.N, 0, 0.40))]
dist[, branches_2005 := pmax(3L, round(pop_2001 / (ratio0 * natl_avg)))]
dist[, ratio := (pop_2001 / branches_2005) / natl_avg]
dist[, underbanked := as.integer(ratio > 1)]
dist[, z := rnorm(.N)]                                  # local boom 2005-12 (unobserved)
dist[, g_branch := 0.25 + 0.20 * underbanked + 0.15 * z + rnorm(.N, 0, 0.08)]
dist[, branches_2012 := round(branches_2005 * exp(g_branch))]
dist[, branches_2012_cf := branches_2005 * exp(g_branch - 0.20 * underbanked)]  # no-policy counterfactual
dist[, `:=`(bpl05 = branches_2005 / pop_2001 * 1e5, bpl12 = branches_2012 / pop_2001 * 1e5,
            bpl12_cf = branches_2012_cf / pop_2001 * 1e5)]
st <- data.table(state01 = 1:n_states, s_eff = rnorm(n_states, 0, 0.15),
                 growth = rnorm(n_states, 0.18, 0.05),
                 pl05 = runif(n_states, 380, 520), pl_ratio = runif(n_states, 1.7, 1.9))
dist <- merge(dist, st, by = "state01")
dist[, mu := 6.05 + s_eff - 0.20 * log(ratio) + rnorm(.N, 0, 0.10)]
dist[, trend := -0.04 * log(ratio) + 0.03 * z]          # remote districts grow slower; booms grow faster
dist[, district_name := sprintf("Synthetic district %d-%02d", state01, dist01)]

# NSS district codes: 61st uses 1..16; 68th splits two districts per state and renumbers
cw61 <- dist[, .(round = 61L, nss_state = state01, nss_district = dist01, state01, dist01)]
cw68 <- dist[, .(round = 68L, nss_state = state01, nss_district = (dist01 * 7L) %% 17L + 1L, state01, dist01)]
split <- cw68[dist01 %in% c(3, 9)][, nss_district := nss_district + 20L]
cw68 <- rbind(cw68, split)
cw <- rbind(cw61, cw68)

# ---- Households --------------------------------------------------------------
mk_round <- function(r) {
  n <- n_rural + n_urban
  h <- dist[rep(seq_len(.N), each = n)]
  h[, sector := rep(c(rep(1L, n_rural), rep(2L, n_urban)), times = nrow(dist))]
  h[, hhid_num := .I]
  # which NSS district code the household carries in this round
  if (r == 68) {
    codes <- cw68[, .(codes = list(nss_district)), by = .(state01, dist01)]
    h <- merge(h, codes, by = c("state01", "dist01"))
    h[, nss_district := vapply(codes, function(cc) cc[sample.int(length(cc), 1)], 1L)]
  } else h[, nss_district := dist01]
  h[, socgroup := sample(c(1, 2, 3, 9), .N, TRUE, prob = c(.12, .20, .40, .28))]
  h[, sc_st := as.integer(socgroup %in% c(1, 2))]
  h[, land := ifelse(runif(.N) < ifelse(sector == 1, .40, .90), 0, round(exp(rnorm(.N, -0.6, 0.9)), 3))]
  h[, aglab := as.integer(sector == 1 & land < 0.1 & runif(.N) < 0.55)]
  h[, hhtype := if (r == 61) ifelse(aglab == 1, 2, sample(c(1, 3, 4, 9), .N, TRUE))
                else ifelse(aglab == 1, 4, sample(c(1, 2, 3, 5, 9), .N, TRUE))]
  h[, hhsize := 1L + rpois(.N, 3.6)]
  h[, educ_code := sample(c(1, 2, 5, 6, 7, 8, 10, 11, 12, 13), .N, TRUE,
                          prob = c(.30, .03, .10, .15, .14, .11, .07, .02, .06, .02))]
  h[, educ_yrs := EDUC_YEARS[as.character(educ_code)]]
  h[, `:=`(head_female = rbinom(.N, 1, 0.10), head_age = sample(22:80, .N, TRUE))]
  bpl <- if (r == 61) h$bpl05 else h$bpl12
  h[, beta_i := BETA * (1 + 0.5 * aglab)]
  h[, logc := mu + 0.25 * (sector == 2) + (r == 68) * (growth + trend) + beta_i * log(bpl) +
             0.02 * educ_yrs - 0.12 * log(hhsize) + 0.05 * log1p(land) - 0.10 * sc_st +
             rnorm(.N, 0, 0.35)]
  # true consumption (2004-05 prices) = comparable part + Block 5.2 part
  h[, s_sens := pmin(0.5, pmax(0.15, 0.30 - 0.08 * (logc - 6.3) + rnorm(.N, 0, 0.03)))]
  h[, infl := if (r == 61) 0 else pmin(0.45, pmax(0.05, 0.25 - 0.15 * (logc - 6.3)))]  # recall inflation
  defl <- if (r == 61) 1 else h$pl_ratio
  h[, comp_nom := exp(logc) * (1 - s_sens) * defl]
  h[, sens_nom := exp(logc) * s_sens * (1 + infl) * defl]       # as reported (monthly)
  h[, mpce_nom := round(comp_nom + sens_nom, 2)]
  h[, weight := round(runif(.N, 200, 3000), 1)]
  h[, hhid := sprintf("%d%02d%03d%06d", r, state01, nss_district, hhid_num)]
  h
}

h61 <- mk_round(61); h68 <- mk_round(68)

write_dta(h61[, .(HHID = hhid, State = sprintf("%02d", state01), District = sprintf("%02d", nss_district),
                  Sector = sector, B3_q1 = hhsize, B3_q4 = hhtype, B3_q6 = socgroup,
                  B3_q7 = ifelse(land > 0, 1L, 2L), B3_q9 = ifelse(land > 0, land, NA),
                  Wgt_Combined = weight)], "data/synthetic/nss61_block3_part1.dta")
write_dta(h61[, .(HHID = hhid, B3_q28 = round(mpce_nom * 0.97, 2), B3_q29 = mpce_nom)],
          "data/synthetic/nss61_block3_part2.dta")
write_dta(h68[, .(HHID = hhid, State_code = sprintf("%02d", state01), District_Code = sprintf("%02d", nss_district),
                  Sector = sector, hh_size = hhsize, HH_Type = hhtype, Social_Group = socgroup,
                  Whether_Land_Owned = ifelse(land > 0, 1L, 2L), Land_Owned = ifelse(land > 0, round(land * 1000), NA),
                  Combined_Multiplier = weight)], "data/synthetic/nss68t2_block3_level2.dta")
write_dta(h68[, .(HHID = hhid, MPCE = round(mpce_nom * 100))], "data/synthetic/nss68t2_block3_level3.dta")  # paise, as in the real file

# Food item files: a cereal item (101), an egg/fish/meat item and that group's
# subtotal row (61st: 180 + 189; 68th: 190 + 199), as in the real files.
# Block 5.2 values cover 30 days (61st) or 7 days (68th).
food <- function(h, r) {
  k <- if (r == 61) 1 else 7 / 30
  it <- if (r == 61) c(180L, 189L) else c(190L, 199L)
  rbind(h[, .(hhid, item = 101L, value = round(comp_nom * hhsize * 0.4, 2))],
        h[, .(hhid, item = it[1], value = round(sens_nom * hhsize * k, 2))],
        h[, .(hhid, item = it[2], value = round(sens_nom * hhsize * k, 2))])
}
f61 <- food(h61, 61); f68 <- food(h68, 68)
write_dta(f61[, .(HHID = hhid, B5_q1 = item, B5_q6 = value)], "data/synthetic/nss61_block5_food.dta")
write_dta(f68[, .(HHID = hhid, Item_Code = item, Total_Consumption_Value = value)], "data/synthetic/nss68t2_block5_food.dta")

# Person files: head + other members
persons <- function(h, r) {
  head <- h[, .(hhid, rel = 1L, sex = ifelse(head_female == 1, 2L, 1L), age = head_age, educ = educ_code)]
  others <- h[rep(seq_len(.N), pmax(hhsize - 1L, 0L)), .(hhid, rel = sample(2:9, .N, TRUE),
               sex = sample(1:2, .N, TRUE), age = sample(0:70, .N, TRUE),
               educ = sample(c(1, 5, 6, 7, 8), .N, TRUE))]
  p <- rbind(head, others)
  if (r == 61) p[, .(HHID = hhid, B4_q3 = rel, B4_q4 = sex, B4_q5 = age, B4_q7 = educ)]
  else         p[, .(HHID = hhid, Relation = rel, Sex = sex, Age = age, Education = educ)]
}
write_dta(persons(h61, 61), "data/synthetic/nss61_block4_persons.dta")
write_dta(persons(h68, 68), "data/synthetic/nss68t2_block4_persons.dta")

fwrite(cw, "data/synthetic/nss_district_crosswalk.csv")
fwrite(dist[, .(state01, dist01, district_name, pop_2001, branches_2005, branches_2012,
                natl_avg = natl_avg, underbanked)], "data/synthetic/district_branches.csv")
fwrite(st[, .(state01, pline_2005 = round(pl05, 2), pline_2012 = round(pl05 * pl_ratio, 2))],
       "data/synthetic/poverty_lines_tendulkar.csv")

# Truth for verification (rural households in treated districts, 2011-12)
tr <- h68[sector == 1 & underbanked == 1]
saveRDS(list(beta = BETA,
             late_true = tr[, weighted.mean(beta_i, weight)],
             fs_true = dist[underbanked == 1, mean(log(bpl12) - log(bpl12_cf))],
             itt_true = tr[, weighted.mean(beta_i * (log(bpl12) - log(bpl12_cf)), weight)]),
        "data/synthetic/truth.rds")
cat(sprintf("Synthetic NSS rounds written: %d + %d households, %d districts (%d underbanked)\n",
            nrow(h61), nrow(h68), nrow(dist), sum(dist$underbanked)))
