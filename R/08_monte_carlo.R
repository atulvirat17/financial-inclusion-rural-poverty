# =============================================================================
# 08_monte_carlo.R — repeat simulate -> clean -> estimate many times
# =============================================================================
# One simulated dataset can be unlucky (e.g. local booms happen to fall more in
# one group of districts). A Monte Carlo shows whether each estimator is right
# ON AVERAGE (bias) and how often its 95% CI covers the truth (coverage).
# Run:  Rscript R/08_monte_carlo.R   (about 2-3 minutes for 20 replications)
# =============================================================================
REPS <- 20
suppressPackageStartupMessages({ library(data.table); library(fixest) })
res <- rbindlist(lapply(seq_len(REPS), function(s) {
  SEED <<- 20261204 + 1000 * s
  invisible(capture.output(source("R/01_simulate_data.R"), source("R/02_clean.R")))
  truth <- readRDS("data/synthetic/truth.rds")
  hh <- readRDS(PROCESSED_RDS); dp <- readRDS(DISTPANEL_RDS)
  ctrl <- paste(CONTROLS, collapse = " + ")
  TR <- "post_bpoor + post_bscst + post_blogc + post_run + post_run_ub"
  f <- function(m, k) c(coef(m)[k], se(m)[k])
  ests <- list(
    `First stage (basic)`  = f(feols(log_bpl ~ treat_post | dist_id + state_round, dp, cluster = ~dist_id), "treat_post"),
    `First stage (+trends)`= f(feols(as.formula(paste("log_bpl ~ treat_post +", TR, "| dist_id + state_round")), dp, cluster = ~dist_id), "treat_post"),
    `OLS`                  = f(feols(as.formula(sprintf("log_mpce ~ log_bpl + %s | state_round", ctrl)), hh, weights = ~weight, cluster = ~dist_id), "log_bpl"),
    `District FE`          = f(feols(as.formula(sprintf("log_mpce ~ log_bpl + %s | dist_id + state_round", ctrl)), hh, weights = ~weight, cluster = ~dist_id), "log_bpl"),
    `2SLS (basic)`         = f(feols(as.formula(sprintf("log_mpce ~ %s | dist_id + state_round | log_bpl ~ treat_post", ctrl)), hh, weights = ~weight, cluster = ~dist_id), "fit_log_bpl"),
    `2SLS (+trends)`       = f(feols(as.formula(sprintf("log_mpce ~ %s + %s | dist_id + state_round | log_bpl ~ treat_post", ctrl, TR)), hh, weights = ~weight, cluster = ~dist_id), "fit_log_bpl"),
    `2SLS (+trends), comparable MPCE` = f(feols(as.formula(sprintf("log_mpce_comp ~ %s + %s | dist_id + state_round | log_bpl ~ treat_post", ctrl, TR)), hh, weights = ~weight, cluster = ~dist_id), "fit_log_bpl"))
  tv <- c(rep(truth$fs_true, 2), rep(truth$late_true, 5))
  cat(sprintf("rep %d done\n", s))
  data.table(rep = s, estimator = names(ests), est = sapply(ests, `[`, 1), se = sapply(ests, `[`, 2), truth = tv)
}))
mc <- res[, .(truth = round(mean(truth), 4), mean_estimate = round(mean(est), 4),
              bias = round(mean(est - truth), 4), sd_across_reps = round(sd(est), 4),
              coverage_95 = round(mean(abs(est - truth) < 1.96 * se), 2)), by = estimator]
print(mc)
fwrite(mc, file.path(TAB_DIR, "monte_carlo_summary.csv"))
# restore the default synthetic dataset
SEED <- 20261204; invisible(capture.output(source("R/01_simulate_data.R"), source("R/02_clean.R")))
