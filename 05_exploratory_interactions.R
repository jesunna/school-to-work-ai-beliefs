# Follow-up of Model 7 (AI threat x human uniqueness; Table 4) and Table S4 (credential barriers x parental education / capital area).
source("00_setup.R"); des <- make_design(readRDS("output/analysis_data.rds")$pp)
# ---- Model 7 (reported in Table 4): simple slopes and variation across waves ----
int <- "ai_threat_z:human_unique_z"; m <- fit_dt(paste(model4, "+", int), des)
slopes <- bind_rows(lapply(-1:1, function(z) cbind(model = "simple slope", term = paste("AI threat at human uniqueness", z, "SD"), hr_lincom(m, setNames(c(1, z), c("ai_threat_z", int))))))
save_csv(slopes, "model7_simple_slopes.csv")
m3 <- fit_dt(paste(model4, "+ ai_threat_z * human_unique_z * period"), des)
cat("Model 7: minimum detectable HR", round(min_detectable(m, int), 3), "| three-way with wave, Wald p =", round(wald_p(m3, ~ai_threat_z:human_unique_z:period), 3), "\n")
# ---- Table S4 ----
save_csv(bind_rows(lapply(c("par_univ", "capital"), function(v) {
  m <- fit_dt(paste0(model4, " + barriers_z:", v), des)
  hr_table(m, paste("barriers x", v)) %>% filter(grepl("barriers_z", term) | term == paste0(v, "yes")) %>% mutate(wald_p = wald_p(m, as.formula(paste0("~barriers_z:", v)))) })), "tableS4.csv")
