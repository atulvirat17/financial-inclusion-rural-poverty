# =============================================================================
# 04_main_regressions.R — first stage, DiD reduced form, OLS vs 2SLS
# =============================================================================
# NSS interviews different households in each round (repeated cross-sections),
# so district fixed effects replace household fixed effects:
#
# First stage (district d, round t):
#   log Branches_dt = pi (Underbanked_d x Post_t) + a_d + l_st + u_dt
# Reduced form (household i):
#   Y_idt = b (Underbanked_d x Post_t) + X_it'g + a_d + l_st + e_idt
# 2SLS:
#   Y_idt = theta * log Branches_dt + X_it'g + a_d + l_st + e_idt,
#   log Branches_dt instrumented by Underbanked_d x Post_t
#
# NSS multipliers as weights; SEs clustered by district (level of treatment).
# =============================================================================
source("R/00_config.R")
hh <- readRDS(PROCESSED_RDS); dp <- readRDS(DISTPANEL_RDS)
ctrl <- paste(CONTROLS, collapse = " + ")
setFixest_dict(c(treat_post = "Underbanked x Post", log_bpl = "log branches per lakh",
                 fit_log_bpl = "log branches per lakh (instrumented)", log_branches = "log branches",
                 log_mpce = "log real MPCE", log_mpce_comp = "log real MPCE, comparable recall", poor = "Poor", pov_gap = "Poverty gap",
                 log_hhsize = "log household size", head_educ = "Head's education (yrs)",
                 head_female = "Female head", head_age = "Head's age", land = "Land owned (ha)",
                 sc_st = "SC/ST", dist_id = "District", state_round = "State x round"))
gm <- list(list(raw = "nobs", clean = "Observations", fmt = 0),
           list(raw = "r.squared", clean = "R2", fmt = 3))
save_tab <- function(models, name, title, ...) {
  for (ext in c("html", "md", "tex"))
    modelsummary(models, output = file.path(TAB_DIR, paste0(name, ".", ext)),
                 stars = c("*" = .1, "**" = .05, "***" = .01), gof_map = gm, title = title, ...)
}

# ---- Table 4: first stage (district panel) and reduced form (households) ---
# First stage in LOGS: underbanked districts start from few branches, so equal
# or faster percentage growth adds fewer branches in levels. A levels DiD would
# break parallel trends mechanically; growth rates do not.
fs_bpl  <- feols(log_bpl ~ treat_post | dist_id + state_round, dp, cluster = ~dist_id)
fs_lev  <- feols(bpl ~ treat_post | dist_id + state_round, dp, cluster = ~dist_id)
rf <- feols(as.formula(sprintf("c(log_mpce, log_mpce_comp, poor, pov_gap) ~ treat_post + %s | dist_id + state_round", ctrl)),
            hh, weights = ~weight, cluster = ~dist_id)
mods4 <- c(list("log branches per lakh" = fs_bpl, "Branches per lakh (levels; see note)" = fs_lev),
           setNames(as.list(rf), c("log real MPCE", "log MPCE (comparable)", "Poor", "Poverty gap")))
save_tab(mods4, "table4_first_stage_reduced_form",
         "First stage (district level) and DiD reduced form (rural households)",
         coef_map = c(treat_post = "Underbanked x Post"),
         notes = "District and state x round FE. Household columns weighted by NSS multipliers, with controls. SEs clustered by district. The levels first stage is shown only to illustrate why logs are used.")

# ---- Table 5: multivariate regression vs causal estimate -------------------
m_ols  <- feols(as.formula(sprintf("log_mpce ~ log_bpl + %s | state_round", ctrl)), hh,
                weights = ~weight, cluster = ~dist_id)
m_fe   <- feols(as.formula(sprintf("log_mpce ~ log_bpl + %s | dist_id + state_round", ctrl)), hh,
                weights = ~weight, cluster = ~dist_id)
m_iv   <- feols(as.formula(sprintf("log_mpce ~ %s | dist_id + state_round | log_bpl ~ treat_post", ctrl)), hh,
                weights = ~weight, cluster = ~dist_id)
m_ivp  <- feols(as.formula(sprintf("poor ~ %s | dist_id + state_round | log_bpl ~ treat_post", ctrl)), hh,
                weights = ~weight, cluster = ~dist_id)
# Preferred: same 2SLS with district 2004-05 traits x Post and running-variable
# trends x Post, which absorb convergence and smooth trend differences
TRENDS <- "post_bpoor + post_bscst + post_blogc + post_run + post_run_ub"
m_ivc  <- feols(as.formula(sprintf("log_mpce ~ %s + %s | dist_id + state_round | log_bpl ~ treat_post", ctrl, TRENDS)), hh,
                weights = ~weight, cluster = ~dist_id)
m_ivcp <- feols(as.formula(sprintf("poor ~ %s + %s | dist_id + state_round | log_bpl ~ treat_post", ctrl, TRENDS)), hh,
                weights = ~weight, cluster = ~dist_id)
m_ivcc <- feols(as.formula(sprintf("log_mpce_comp ~ %s + %s | dist_id + state_round | log_bpl ~ treat_post", ctrl, TRENDS)), hh,
                weights = ~weight, cluster = ~dist_id)
F_iv <- fitstat(m_iv, "ivwald1")[[1]]$stat
Fs <- sapply(list(m_iv, m_ivc, m_ivcc, m_ivcp), function(m) sprintf("%.1f", fitstat(m, "ivwald1")[[1]]$stat))
save_tab(list("OLS" = m_ols, "District FE" = m_fe, "2SLS" = m_iv, "2SLS + trends" = m_ivc,
              "2SLS + trends: comparable MPCE" = m_ivcc, "2SLS + trends: Poor" = m_ivcp),
         "table5_ols_fe_iv", "Multivariate regression vs. causal estimates: elasticity of MPCE to bank branches",
         coef_map = c(log_bpl = "log branches per lakh", fit_log_bpl = "log branches per lakh",
                      log_hhsize = "log household size", head_educ = "Head's education (yrs)",
                      head_female = "Female head", land = "Land owned (ha)", sc_st = "SC/ST"),
         add_rows = data.frame(term = c("First-stage F (cluster-robust)", "District FE", "Trend controls"),
                               a = c("", "No", "No"), b = c("", "Yes", "No"), c = c(Fs[1], "Yes", "No"),
                               d = c(Fs[2], "Yes", "Yes"), e = c(Fs[3], "Yes", "Yes"), f = c(Fs[4], "Yes", "Yes")),
         notes = "Columns 1-4: log real MPCE (2011-12 on Type 2 / MMRP); column 5: MPCE excluding items with different recall periods across rounds; column 6: poverty headcount. Trend controls = district 2004-05 poverty, SC/ST share and mean log MPCE x Post, and log(pop per branch / national average) x Post on each side of the cutoff. Weighted; SEs clustered by district.")

key <- data.table(
  model = c("FS: log_bpl", "FS: bpl levels", "RF: log_mpce", "RF: log_mpce_comp", "RF: poor", "RF: pov_gap",
            "OLS: log_bpl->log_mpce", "DistFE: log_bpl->log_mpce", "2SLS: log_bpl->log_mpce", "2SLS: log_bpl->poor",
            "2SLS+trends: log_bpl->log_mpce", "2SLS+trends: log_bpl->poor", "2SLS+trends: log_bpl->log_mpce_comp"),
  est = c(coef(fs_bpl)[1], coef(fs_lev)[1], sapply(rf, function(m) coef(m)["treat_post"]),
          coef(m_ols)["log_bpl"], coef(m_fe)["log_bpl"], coef(m_iv)["fit_log_bpl"], coef(m_ivp)["fit_log_bpl"],
          coef(m_ivc)["fit_log_bpl"], coef(m_ivcp)["fit_log_bpl"], coef(m_ivcc)["fit_log_bpl"]),
  se  = c(se(fs_bpl)[1], se(fs_lev)[1], sapply(rf, function(m) se(m)["treat_post"]),
          se(m_ols)["log_bpl"], se(m_fe)["log_bpl"], se(m_iv)["fit_log_bpl"], se(m_ivp)["fit_log_bpl"],
          se(m_ivc)["fit_log_bpl"], se(m_ivcp)["fit_log_bpl"], se(m_ivcc)["fit_log_bpl"]))
key[, `:=`(est = round(est, 4), se = round(se, 4), t = round(est / se, 2))]
fwrite(key, file.path(TAB_DIR, "key_estimates.csv"))
print(key); cat(sprintf("First-stage F: %.1f\n", F_iv))
