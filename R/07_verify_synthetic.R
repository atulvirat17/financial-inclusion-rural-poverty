# =============================================================================
# 07_verify_synthetic.R — do the estimators recover the effect built in?
# (Only meaningful with USE_SYNTHETIC = TRUE)
# =============================================================================
source("R/00_config.R")
truth <- readRDS("data/synthetic/truth.rds")
key <- fread(file.path(TAB_DIR, "key_estimates.csv"))
rob <- fread(file.path(TAB_DIR, "table6_robustness.csv"))
g <- function(m) key[model == m]
r <- function(chk, y) rob[Check == chk & Outcome == y]
comb <- "Combined: traits + running-var trends x Post"

chk <- data.table(
  Test = c("2SLS + trends, comparable MPCE: within 2 SE of true elasticity",
           "Cross-sectional OLS biased upward",
           "District-FE OLS biased upward",
           "Combined-spec first stage within 2 SE of true effect",
           "Combined-spec DiD on comparable MPCE within 2 SE of true ITT",
           "Placebo cutoffs: no significant first-stage jump"),
  Pass = c(abs(g("2SLS+trends: log_bpl->log_mpce_comp")$est - truth$late_true) < 2 * g("2SLS+trends: log_bpl->log_mpce_comp")$se,
           g("OLS: log_bpl->log_mpce")$est > truth$late_true,
           g("DistFE: log_bpl->log_mpce")$est > truth$late_true,
           abs(r(comb, "log_branches_pl")$Estimate - truth$fs_true) < 2 * r(comb, "log_branches_pl")$SE,
           abs(r(comb, "log_mpce_comp")$Estimate - truth$itt_true) < 2 * r(comb, "log_mpce_comp")$SE,
           rob[grepl("PLACEBO", Check) & Outcome == "log_branches_pl", all(abs(Estimate / SE) < 1.96)]))

cat(sprintf("\nTRUE: elasticity %.4f | first stage %.3f | ITT on log MPCE %.4f\n",
            truth$late_true, truth$fs_true, truth$itt_true))
cat(sprintf("EST : OLS %.4f | District FE %.4f | 2SLS %.4f (se %.4f) | 2SLS+trends %.4f (se %.4f)\n",
            g("OLS: log_bpl->log_mpce")$est, g("DistFE: log_bpl->log_mpce")$est,
            g("2SLS: log_bpl->log_mpce")$est, g("2SLS: log_bpl->log_mpce")$se,
            g("2SLS+trends: log_bpl->log_mpce")$est, g("2SLS+trends: log_bpl->log_mpce")$se))
cat(sprintf("RECALL: basic DiD reported MPCE %.4f vs comparable %.4f | 2SLS+trends reported %.4f vs comparable %.4f (se %.4f)\n",
            g("RF: log_mpce")$est, g("RF: log_mpce_comp")$est, g("2SLS+trends: log_bpl->log_mpce")$est,
            g("2SLS+trends: log_bpl->log_mpce_comp")$est, g("2SLS+trends: log_bpl->log_mpce_comp")$se))
cat(sprintf("      first stage basic %.3f (se %.3f) | ITT basic %.4f | ITT combined (comparable) %.4f (se %.4f)\n",
            g("FS: log_bpl")$est, g("FS: log_bpl")$se, g("RF: log_mpce")$est,
            r(comb, "log_mpce_comp")$Estimate, r(comb, "log_mpce_comp")$SE))
print(chk)
fwrite(chk, file.path(TAB_DIR, "synthetic_verification.csv"))
if (!all(chk$Pass)) warning("Some verification checks failed: inspect before trusting the pipeline.")
