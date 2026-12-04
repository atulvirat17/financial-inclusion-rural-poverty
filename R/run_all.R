# run_all.R — from the project root:  Rscript R/run_all.R
source("R/00_config.R")
if (USE_SYNTHETIC) source("R/01_simulate_data.R")
for (s in c("R/02_clean.R", "R/03_descriptives.R", "R/04_main_regressions.R",
            "R/05_robustness.R", "R/06_heterogeneity.R")) {
  cat("\n==========", s, "==========\n"); source(s)
}
if (USE_SYNTHETIC) source("R/07_verify_synthetic.R")
cat("\nAll done. Tables in output/tables, figures in output/figures.\n")
