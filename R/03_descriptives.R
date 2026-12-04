# =============================================================================
# 03_descriptives.R — summary statistics, baseline balance, raw DiD, figures
# =============================================================================
source("R/00_config.R")
hh <- readRDS(PROCESSED_RDS); dp <- readRDS(DISTPANEL_RDS)
wm <- function(x, w) weighted.mean(x, w, na.rm = TRUE)

# ---- Table 1: weighted summary statistics by round ---------------------------
vars <- c(real_mpce = "MPCE, 2004-05 Rs (MRP)", poor = "Below Tendulkar line",
          pov_gap = "Poverty gap (FGT1)", hhsize = "Household size",
          head_educ = "Head's education (years)", head_female = "Female-headed",
          land = "Land owned (ha)", sc_st = "SC/ST", aglab = "Agricultural labour hh",
          bpl = "Branches per lakh people (district)")
t1 <- rbindlist(lapply(names(vars), function(v)
  hh[, .(Variable = vars[[v]],
         `2004-05` = round(wm(get(v)[round == 61], weight[round == 61]), 3),
         `2011-12` = round(wm(get(v)[round == 68], weight[round == 68]), 3))]))
t1 <- rbind(t1, data.table(Variable = "Households (unweighted N)",
                           `2004-05` = sum(hh$round == 61), `2011-12` = sum(hh$round == 68)))
fwrite(t1, file.path(TAB_DIR, "table1_summary_stats.csv"))

# ---- Table 2: 2004-05 balance between district groups ----------------------
# Levels are expected to differ (that is why districts were targeted); DiD
# needs parallel trends, not equal levels. Near the cutoff they should be closer.
bal_vars <- c("log_mpce", "poor", "hhsize", "head_educ", "land", "sc_st", "aglab")
balance <- function(dat, label) rbindlist(lapply(bal_vars, function(v) {
  m <- feols(as.formula(paste(v, "~ underbanked")), dat, weights = ~weight, cluster = ~dist_id)
  data.table(Sample = label, Variable = v, Other = round(coef(m)[1], 3),
             Underbanked = round(sum(coef(m)), 3), Difference = round(coef(m)[2], 3),
             p_value = round(pvalue(m)[2], 3))
}))
b <- hh[round == 61]
fwrite(rbind(balance(b, "All districts"),
             balance(b[abs(run) <= RD_BANDWIDTHS[2]], sprintf("|log ratio| <= %.2f", RD_BANDWIDTHS[2]))),
       file.path(TAB_DIR, "table2_baseline_balance.csv"))

# ---- Table 3: raw 2x2 DiD of weighted means ---------------------------------
did <- function(v, dat, w = "weight") {
  m <- dat[, .(m = weighted.mean(get(v), get(w))), by = .(underbanked, round)]
  g <- function(u, r) m[underbanked == u & round == r, m]
  data.table(Outcome = v, `Other 2005` = g(0, 61), `Other 2012` = g(0, 68),
             `Underbanked 2005` = g(1, 61), `Underbanked 2012` = g(1, 68),
             DiD = (g(1, 68) - g(1, 61)) - (g(0, 68) - g(0, 61)))
}
dp[, w1 := 1]
t3 <- rbind(did("bpl", dp, "w1"), did("log_bpl", dp, "w1"), did("log_mpce", hh), did("poor", hh), did("pov_gap", hh))
fwrite(t3[, lapply(.SD, function(x) if (is.numeric(x)) round(x, 4) else x)],
       file.path(TAB_DIR, "table3_raw_did_means.csv"))

# ---- Figure 1: DiD means -------------------------------------------------------
lab <- c(bpl = "Bank branches per lakh people", log_mpce = "Log real MPCE", poor = "Poverty headcount")
f1 <- rbind(dp[, .(mean = mean(bpl), se = sd(bpl) / sqrt(.N)), by = .(underbanked, round)][, outcome := lab[["bpl"]]],
            rbindlist(lapply(c("log_mpce", "poor"), function(v)
              hh[, .(mean = wm(get(v), weight), se = sd(get(v)) / sqrt(.N)), by = .(underbanked, round)][
                , outcome := lab[[v]]])))
f1[, group := factor(underbanked, 0:1, c("Other districts", "Underbanked districts (treated)"))]
f1[, year := factor(round, c(61, 68), c("2004-05", "2011-12"))]
f1[, outcome := factor(outcome, levels = lab)]
p1 <- ggplot(f1, aes(year, mean, colour = group, group = group)) +
  geom_line(linewidth = 0.9) + geom_point(size = 2.2) +
  geom_errorbar(aes(ymin = mean - 1.96 * se, ymax = mean + 1.96 * se), width = 0.06) +
  facet_wrap(~outcome, scales = "free_y") +
  scale_colour_manual(values = c("#7A7A7A", "#1F5FA8")) +
  labs(x = NULL, y = NULL, colour = NULL,
       title = "Branches, consumption and poverty before and after the 2005 policy",
       subtitle = "Rural households (NSS 61st and 68th rounds); weighted means with 95% CIs") +
  theme_minimal(base_size = 11) + theme(legend.position = "bottom")
ggsave(file.path(FIG_DIR, "fig1_did_means.png"), p1, width = 9.5, height = 4, dpi = 200)

# ---- Figure 2: first stage at the cutoff (district level) ------------------
w <- dcast(dp, dist_id + run ~ round, value.var = "log_bpl")
setnames(w, c("61", "68"), c("b05", "b12"))
w[, d_bpl := b12 - b05]
w[, bin := cut(run, seq(-1.5, 1.5, 0.1))]
bins <- w[!is.na(bin), .(run = mean(run), d_bpl = mean(d_bpl)), by = bin]
p2 <- ggplot() +
  geom_point(data = w[abs(run) <= 1.5], aes(run, d_bpl), colour = "grey80", size = 0.8) +
  geom_point(data = bins, aes(run, d_bpl), colour = "#1F5FA8", size = 2.4) +
  geom_smooth(data = w[run < 0 & run > -1.5], aes(run, d_bpl), method = "lm", formula = y ~ x, colour = "black") +
  geom_smooth(data = w[run >= 0 & run < 1.5], aes(run, d_bpl), method = "lm", formula = y ~ x, colour = "black") +
  geom_vline(xintercept = 0, linetype = "dashed") +
  labs(x = "log(district population per branch / national average), 2005",
       y = "Change in log branches per lakh, 2005-2012",
       title = "First stage: branch growth at the underbanked cutoff",
       subtitle = "Grey dots: districts; blue dots: bin means") +
  theme_minimal(base_size = 11)
ggsave(file.path(FIG_DIR, "fig2_first_stage_cutoff.png"), p2, width = 7, height = 4.5, dpi = 200)

cat("Descriptives done: tables 1-3, figures 1-2\n")
