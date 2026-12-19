# Robustness analyses (Section 3.4), subpopulation check, and original Cox specification.
source("00_setup.R"); d <- readRDS("output/analysis_data.rds"); df <- d$df; pp <- d$pp
keep <- function(m, label, data) hr_table(m, label) %>% filter(term %in% focal) %>% mutate(N = n_distinct(data$pid), events = sum(data$y))

women <- pp %>% filter(gender_f == "female")
complete <- pp %>% filter(field != "missing", gpa_miss == 0, par_univ != "missing", capital != "missing", intern != "missing", selfeff_miss == 0) %>% droplevels()
# Clock starts at the first wave in which the respondent was no longer enrolled; earlier events are excluded
exit <- pp %>% inner_join(d$first_left, by = "pid") %>% group_by(pid) %>% filter(!any(y == 1 & wave < w_left)) %>% ungroup() %>%
  filter(wave >= w_left) %>% mutate(since = factor(wave - w_left + 1), calendar = factor(wave))
# Single items as response categories; values endorsed by fewer than 100 respondents merged toward the center
cats <- pp %>% mutate(hu_c = factor(pmax(human_unique, 3)), eb_c = factor(barriers), ai_c = factor(pmax(round(ai_threat), 3)))
# Design specified for all Wave 4 respondents; estimation restricted to the analytic sample
full <- bind_rows(pp %>% mutate(insample = TRUE, stratum = as.character(stratum)),
                  d$w4_design %>% filter(!pid %in% pp$pid) %>% transmute(pid, aid, wt4, stratum = as.character(stratum), insample = FALSE))

jobs <- list(
  function() keep(fit_dt(model4, make_design(pp)), "Primary (Model 4)", pp),
  function() keep(fit_dt(sub("gender_f + ", "", model4, fixed = TRUE), make_design(women)), "Women only", women),
  function() keep(fit_dt(gsub(" \\+ (gpa|selfeff)_miss", "", model4), make_design(complete)), "Complete cases", complete),
  function() keep(fit_dt(paste(paste(focal, collapse = " + "), "+ since + calendar + school_f + gender_f + entry_f + leave_w4 +", covs), make_design(exit)), "Clock starts at leaving school", exit),
  function() keep(fit_dt(model4, subset(make_design(full), insample)), "Subpopulation of all Wave 4 respondents", pp),
  function() { m <- fit_dt(paste("hu_c + eb_c + ai_c +", controls), make_design(cats))
    hr_table(m, "Response categories") %>% filter(grepl("_c[0-9]", term)) %>% mutate(wald_p = sapply(substr(term, 1, 4), function(v) wald_p(m, as.formula(paste("~", v))))) })
res <- parallel::mclapply(jobs, function(f) f(), mc.cores = if (.Platform$OS.type == "windows") 1 else 3)
save_csv(bind_rows(res[1:5]), "robustness.csv"); save_csv(res[[6]], "robustness_categories.csv")

# ---- Original specification: design-based Cox model ----
cx <- svycoxph(Surv(time, event) ~ ai_threat_z + human_unique_z + barriers_z + gender_f + entry_f + leave_w4 + strata(school_f), design = make_design(df))
save_csv(hr_table(cx, "Cox (original)") %>% filter(term %in% focal), "cox_original.csv")
df$w <- df$wt4 / mean(df$wt4)   # proportional hazards test with school type as a covariate
print(cox.zph(coxph(Surv(time, event) ~ ai_threat_z + human_unique_z + barriers_z + gender_f + school_f + entry_f + leave_w4, df, weights = w)))
