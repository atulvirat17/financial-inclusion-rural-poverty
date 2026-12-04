# =============================================================================
# 05_robustness.R — threats to identification
# =============================================================================
#  A. Local DiD near the cutoff (RD logic)
#  B. District 2004-05 traits x Post (catch-up / convergence)
#  C. Running-variable trends x Post (smooth differences in trends)
#  D. Combined B + C (preferred conservative specification)
#  E. Unweighted
#  F. Placebo cutoffs
# Each check is run for the first stage (district panel) and the reduced form.
# =============================================================================
source("R/00_config.R")
hh <- readRDS(PROCESSED_RDS); dp <- readRDS(DISTPANEL_RDS)
ctrl <- paste(CONTROLS, collapse = " + ")

est <- function(dh, dd, extra = "", label, weighted = TRUE) {
  fs <- feols(as.formula(paste("log_bpl ~ treat_post", extra, "| dist_id + state_round")), dd, cluster = ~dist_id)
  out <- data.table(Check = label, Outcome = "log_branches_pl", Estimate = coef(fs)["treat_post"],
                    SE = se(fs)["treat_post"], Districts = uniqueN(dd$dist_id))
  for (y in c("log_mpce", "log_mpce_comp", "poor")) {
    m <- feols(as.formula(sprintf("%s ~ treat_post %s + %s | dist_id + state_round", y, extra, ctrl)),
               dh, weights = if (weighted) ~weight else NULL, cluster = ~dist_id)
    out <- rbind(out, data.table(Check = label, Outcome = y, Estimate = coef(m)["treat_post"],
                                 SE = se(m)["treat_post"], Districts = uniqueN(dh$dist_id)))
  }
  out
}

tB <- "+ post_bpoor + post_bscst + post_blogc"
tC <- "+ post_run + post_run_ub"
res <- list(est(hh, dp, label = "Baseline (all districts)"))
for (h in RD_BANDWIDTHS)
  res[[length(res) + 1]] <- est(hh[abs(run) <= h], dp[abs(run) <= h],
                                label = sprintf("Local: |log ratio| <= %.2f", h))
res[[length(res) + 1]] <- est(hh, dp, tB, "District 2004-05 traits x Post")
res[[length(res) + 1]] <- est(hh, dp, tC, "Running-variable trends x Post")
res[[length(res) + 1]] <- est(hh, dp, paste(tB, tC), "Combined: traits + running-var trends x Post")
res[[length(res) + 1]] <- est(hh, dp, label = "Unweighted", weighted = FALSE)
for (c0 in PLACEBO_CUTS) {
  keep <- function(x) if (c0 < 1) x[ratio < 1] else x[ratio > 1]
  h2 <- keep(copy(hh)); d2 <- keep(copy(dp))
  h2[, treat_post := as.integer(ratio > c0) * post]; d2[, treat_post := as.integer(ratio > c0) * post]
  res[[length(res) + 1]] <- est(h2, d2, label = sprintf("PLACEBO cutoff at %.2f x national avg", c0))
}

rob <- rbindlist(res)
rob[, `:=`(Estimate = round(Estimate, 4), SE = round(SE, 4),
           Stars = fifelse(abs(Estimate / SE) > 2.576, "***", fifelse(abs(Estimate / SE) > 1.96, "**",
                   fifelse(abs(Estimate / SE) > 1.645, "*", ""))))]
fwrite(rob, file.path(TAB_DIR, "table6_robustness.csv"))
fwrite(dcast(rob, Check ~ Outcome, value.var = c("Estimate", "SE")),
       file.path(TAB_DIR, "table6_robustness_wide.csv"))

rob[, Check := factor(Check, levels = rev(unique(Check)))]
p3 <- ggplot(rob, aes(Estimate, Check)) +
  geom_vline(xintercept = 0, colour = "grey50") +
  geom_errorbar(aes(xmin = Estimate - 1.96 * SE, xmax = Estimate + 1.96 * SE), width = 0.2, orientation = "y") +
  geom_point(aes(colour = grepl("PLACEBO", Check)), size = 2) +
  scale_colour_manual(values = c("#1F5FA8", "#C0392B"), guide = "none") +
  facet_wrap(~Outcome, scales = "free_x", labeller = as_labeller(c(
    log_branches_pl = "First stage: log branches per lakh", log_mpce = "log real MPCE", log_mpce_comp = "log MPCE, comparable recall", poor = "Poverty"))) +
  labs(x = "DiD estimate (95% CI)", y = NULL, title = "Robustness checks; placebo cutoffs in red") +
  theme_minimal(base_size = 10)
ggsave(file.path(FIG_DIR, "fig3_robustness.png"), p3, width = 13, height = 4.8, dpi = 200)
print(rob[, .(Check, Outcome, Estimate, SE, Stars)])
