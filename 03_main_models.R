# Table 4 (Models 1-7), Wald tests, minimum detectable effects, and Figure 3.
source("00_setup.R"); d <- readRDS("output/analysis_data.rds"); df <- d$df; pp <- d$pp; des <- make_design(pp)
rhs <- list(M1 = controls, M2 = paste("ai_threat_z +", controls), M3 = paste("ai_threat_z + human_unique_z +", controls), M4 = model4,
            M5 = paste(model4, "+ ai_threat_z:barriers_z"), M6 = paste(model4, "+ ai_threat_z:barriers_z + human_unique_z:barriers_z"),
            M7 = paste(model4, "+ ai_threat_z:human_unique_z"))   # Model 7 adds its interaction to Model 4
fits <- parallel::mclapply(rhs, fit_dt, design = des, mc.cores = if (.Platform$OS.type == "windows") 1 else 3)
co <- bind_rows(Map(hr_table, fits, names(fits)))
save_csv(co, "table4_all_coefficients.csv")
save_csv(co %>% mutate(cell = sprintf("%.3f%s [%.3f, %.3f]", HR, star(p), lo, hi)) %>% select(term, model, cell) %>% pivot_wider(names_from = model, values_from = cell, values_fill = ""), "table4.csv")
added <- c(M2 = "ai_threat_z", M3 = "human_unique_z", M4 = "barriers_z", M5 = "ai_threat_z:barriers_z", M6 = "human_unique_z:barriers_z", M7 = "ai_threat_z:human_unique_z")
tests <- c(sapply(names(added), function(m) wald_p(fits[[m]], as.formula(paste("~", added[[m]])))),
           field_M4 = wald_p(fits$M4, ~field), all_added_covariates_M4 = wald_p(fits$M4, as.formula(paste("~", covs))))
save_csv(data.frame(test = names(tests), p = tests), "table4_wald_tests.csv")
save_csv(rbind(data.frame(interaction = added[["M5"]], t(min_detectable(fits$M6, added[["M5"]]))),
               data.frame(interaction = added[["M6"]], t(min_detectable(fits$M6, added[["M6"]]))),
               data.frame(interaction = added[["M7"]], t(min_detectable(fits$M7, added[["M7"]])))), "minimum_detectable_effects.csv")

# Association of human uniqueness belief before and after adjusting only for the self-efficacy proxy
b0 <- paste(paste(focal, collapse = " + "), "+ left_school +", baseline)
cat("Human uniqueness HR without / with self-efficacy proxy:",
    round(exp(coef(fit_dt(b0, des))["human_unique_z"]), 3), "/", round(exp(coef(fit_dt(paste(b0, "+ selfeff_z + selfeff_miss"), des))["human_unique_z"]), 3), "\n")

# ---- Figure 3: adjusted survival curves with simulation-based 95% bands (2,000 draws) ----
m <- fits$M4; b <- coef(m); set.seed(2026); B <- MASS::mvrnorm(2000, b, vcov(m))
prof <- with(df, gender_f == "female" & entry_f == "2018" & school_f == "univ" & leave_w4 == 0)
cat(sprintf("Profile shown in Figure 3: %.1f%% of the sample\n", 100 * mean(prof)))
ref <- pp[1, ]; for (f in c("field", "par_univ", "capital", "intern", "school_f", "entry_f", "gender_f")) ref[[f]] <- factor(levels(pp[[f]])[1], levels = levels(pp[[f]]))
ref$gender_f <- factor("female", levels = levels(pp$gender_f)); ref[c(focal, "leave_w4", "left_school", "gpa_z", "gpa_miss", "selfeff_z", "selfeff_miss")] <- 0
curve <- function(var, val) {
  nd <- ref[rep(1, 3), ]; nd$period <- factor(1:3); nd[[var]] <- val; tt <- delete.response(terms(m))
  X <- model.matrix(tt, model.frame(tt, nd, xlev = m$xlevels))[, names(b)]
  S <- function(beta) cumprod(exp(-exp(drop(X %*% beta)))); sims <- apply(B, 1, S)
  data.frame(predictor = var, level = ifelse(val < 0, "Low (-1 SD)", "High (+1 SD)"), wave = 4:7, surv = c(1, S(b)), lo = c(1, apply(sims, 1, quantile, .025)), hi = c(1, apply(sims, 1, quantile, .975)))
}
cur <- bind_rows(lapply(focal, function(v) bind_rows(curve(v, -1), curve(v, 1))))
save_csv(cur, "figure3_adjusted_curves.csv")
cur$predictor <- factor(cur$predictor, focal, c("AI threat perception", "Human uniqueness belief", "Perceived educational credential barriers"))
fig3 <- ggplot(cur, aes(wave, surv, colour = level, fill = level)) + geom_ribbon(aes(ymin = lo, ymax = hi), alpha = .15, colour = NA) + geom_line(linewidth = .9) + geom_point() + facet_wrap(~predictor) +
  scale_colour_manual(values = c("#1F4E79", "#8AA9C9"), name = NULL) + scale_fill_manual(values = c("#1F4E79", "#8AA9C9"), name = NULL) +
  scale_x_continuous(labels = function(x) paste0("W", x)) + scale_y_continuous(limits = c(0, 1), labels = scales::percent) + labs(x = NULL, y = "Proportion not yet employed") + theme_minimal() + theme(legend.position = "bottom")
ggsave("output/figure3_adjusted_curves.png", fig3, width = 11, height = 4.2, dpi = 300, bg = "white")
