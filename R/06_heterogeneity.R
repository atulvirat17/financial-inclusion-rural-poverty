# =============================================================================
# 06_heterogeneity.R — who benefits? triple differences
# =============================================================================
#   Y = b1 (UB x Post) + b2 (UB x Post x G) + (Post x G) + (UB x G) + G + X + a_d + l_st
# Groups: SC/ST, landless, agricultural-labour households, female-headed.
# Caveat: in repeated cross-sections the group is measured in the same round as
# the outcome, so it could itself respond to the policy (e.g. land sales).
# =============================================================================
source("R/00_config.R")
hh <- readRDS(PROCESSED_RDS)
ctrl <- paste(setdiff(CONTROLS, c("sc_st", "head_female", "land")), collapse = " + ")
groups <- c(sc_st = "SC/ST household", landless = "Landless", aglab = "Agricultural labour household",
            head_female = "Female-headed")

het <- rbindlist(lapply(names(groups), function(g) {
  hh[, `:=`(G = get(g), tpG = treat_post * get(g), postG = post * get(g), ubG = underbanked * get(g))]
  rbindlist(lapply(c("log_mpce", "poor"), function(y) {
    m <- feols(as.formula(sprintf("%s ~ treat_post + tpG + postG + ubG + G + %s | dist_id + state_round", y, ctrl)),
               hh, weights = ~weight, cluster = ~dist_id)
    V <- vcov(m); b0 <- coef(m)["treat_post"]
    data.table(Group = groups[[g]], Outcome = y, Subgroup = c("No", "Yes"),
               Estimate = c(b0, b0 + coef(m)["tpG"]),
               SE = c(se(m)["treat_post"], sqrt(V["treat_post", "treat_post"] + V["tpG", "tpG"] + 2 * V["treat_post", "tpG"])),
               p_diff = pvalue(m)["tpG"])
  }))
}))
het[, `:=`(Estimate = round(Estimate, 4), SE = round(SE, 4), p_diff = round(p_diff, 3))]
fwrite(het, file.path(TAB_DIR, "table7_heterogeneity.csv"))

p4 <- ggplot(het, aes(Estimate, Group, colour = Subgroup)) +
  geom_vline(xintercept = 0, colour = "grey50") +
  geom_pointrange(aes(xmin = Estimate - 1.96 * SE, xmax = Estimate + 1.96 * SE),
                  position = position_dodge(width = 0.5), size = 0.3) +
  facet_wrap(~Outcome, scales = "free_x", labeller = as_labeller(c(log_mpce = "log real MPCE", poor = "Poverty"))) +
  scale_colour_manual(values = c(No = "#7A7A7A", Yes = "#1F5FA8")) +
  labs(x = "DiD estimate (95% CI)", y = NULL, colour = "In group?", title = "Who gains from branch expansion?") +
  theme_minimal(base_size = 10) + theme(legend.position = "bottom")
ggsave(file.path(FIG_DIR, "fig4_heterogeneity.png"), p4, width = 9, height = 4, dpi = 200)
print(het)
