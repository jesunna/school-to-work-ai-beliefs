# Runs the full analysis. Start R in this folder, then: source("run_all.R")
for (f in c("01_prepare_data.R", "02_descriptives.R", "03_main_models.R", "04_time_varying_associations.R", "05_exploratory_interactions.R", "06_robustness.R", "07_figure1.R")) {
  cat("\n=====", f, "=====\n"); source(f, local = new.env())
}
writeLines(capture.output(sessionInfo()), "output/session_info.txt")
