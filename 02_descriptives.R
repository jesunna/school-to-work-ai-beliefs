# Table 1, Table 3, Table S2, reliabilities, and Figure 2 (Kaplan-Meier).
source("00_setup.R"); d <- readRDS("output/analysis_data.rds"); df <- d$df; e <- d$elig

# ---- Table 1 ----
pct <- function(name, x) { t <- table(x); data.frame(variable = name, level = names(t), n = as.integer(t), percent = round(100 * as.integer(t) / nrow(df), 1)) }
tab1 <- bind_rows(pct("Gender", df$gender_f), pct("School type", df$school_f), pct("Year of entry", as.character(df$entry_f)), pct("On leave", df$leave_w4),
                  pct("Event by wave", ifelse(df$event == 1, paste("Wave", df$time + 4), NA)), pct("Outcome", df$reason), pct("Field", df$field),
                  pct("Parent with four-year degree", df$par_univ), pct("Capital area", df$capital), pct("Internship", df$intern))
save_csv(tab1, "table1_sample.csv")
cat("Alpha, AI threat:", round(alpha(df[paste0("A_Q22A", 1:4)]), 3), "| self-efficacy proxy:", round(alpha(select(df, starts_with("se_"))), 3), "\n")
cat("Ever observed to leave higher education:", nrow(d$first_left), "| schools:", n_distinct(df$aid), "\n")

# ---- Table 3 ----
x <- df %>% transmute(`AI threat perception` = ai_threat, `Human uniqueness belief` = human_unique, `Perceived educational credential barriers` = barriers,
  `General self-efficacy (proxy)` = selfeff, GPA = gpa, `Parent with four-year degree` = ifelse(par_univ == "missing", NA, par_univ == "yes"),
  `Capital-area residence` = capital == "yes", Female = gender_f == "female", `Vocational college` = school_f == "junior", `On leave at Wave 4` = leave_w4) %>% mutate(across(everything(), as.numeric))
r <- sapply(x[1:3], function(a) sapply(x, function(b) { if (identical(a, b)) return(""); t <- cor.test(a, b); sprintf("%.2f%s", t$estimate, star(t$p.value)) }))
save_csv(data.frame(Variable = names(x), M = round(sapply(x, mean, na.rm = TRUE), 2), SD = round(sapply(x, sd, na.rm = TRUE), 2), r), "table3_correlations.csv")

# ---- Table S2: included vs. excluded eligible respondents ----
na_if_missing <- function(f) ifelse(f == "missing", NA, f == "yes")
v <- with(e, list(Female = gender == 2, `Vocational college` = school_f == "junior", `On leave at Wave 4` = leave_w4 == 1, `Entered college in 2018` = entry_f == "2018",
  `Parent with four-year degree` = na_if_missing(par_univ), `Capital-area residence` = na_if_missing(capital), `Internship experience` = na_if_missing(intern),
  GPA = gpa, `General self-efficacy (proxy)` = selfeff, `AI threat perception` = ai_threat, `Human uniqueness belief` = human_unique, `Perceived educational credential barriers` = barriers))
tabS2 <- bind_rows(lapply(names(v), function(n) {
  a <- as.numeric(v[[n]]); g <- e$included; i <- a[g]; o <- a[!g]
  p <- if (all(a %in% c(0, 1, NA))) chisq.test(table(a, g))$p.value else t.test(a ~ g)$p.value
  data.frame(variable = n, included = mean(i, na.rm = TRUE), excluded = mean(o, na.rm = TRUE), n_excluded = sum(!is.na(o)),
             SMD = (mean(i, na.rm = TRUE) - mean(o, na.rm = TRUE)) / sqrt((var(i, na.rm = TRUE) + var(o, na.rm = TRUE)) / 2), p = p) }))
save_csv(tabS2, "tableS2_selection.csv")

# ---- Table S3: correlations among the focal variables and covariates ----
yes_no <- function(x) ifelse(x == "missing", NA, as.numeric(x == "yes"))
X <- with(df, data.frame(ai_threat, human_unique, barriers, selfeff, gpa, par_univ = yes_no(par_univ), capital = yes_no(capital), intern = yes_no(intern),
  female = as.numeric(gender_f == "female"), vocational = as.numeric(school_f == "junior"), entry_2017 = as.numeric(entry_f == "2017"), entry_2019 = as.numeric(entry_f == "2019"), leave_w4))
tabS3 <- outer(seq_along(X), seq_along(X), Vectorize(function(i, j) { if (j >= i) return(""); r <- cor.test(X[[i]], X[[j]]); sprintf("%.2f%s", r$estimate, star(r$p.value)) }))
save_csv(data.frame(variable = names(X), n = colSums(!is.na(X)), tabS3), "tableS3_correlations.csv")

# ---- Kaplan-Meier estimates and Figure 2 ----
df$w <- df$wt4 / mean(df$wt4)
cum <- function(f) round(100 * (1 - summary(f)$surv), 1)
cat("Cumulative probability of employment (%), weighted:", cum(survfit(Surv(time, event) ~ 1, df, weights = w)),
    "| unweighted:", cum(survfit(Surv(time, event) ~ 1, df)), "\n")
s <- summary(survfit(Surv(time, event) ~ school_f, df, weights = w))
km <- data.frame(time = s$time, surv = s$surv, lo = s$lower, hi = s$upper, grp = sub("school_f=", "", s$strata))
save_csv(km, "figure2_km.csv")
km <- bind_rows(lapply(split(km, km$grp), function(k) bind_rows(data.frame(time = 0, surv = 1, lo = 1, hi = 1, grp = k$grp[1]), k, transform(k[3, ], time = 3.3)))) %>%
  mutate(grp = factor(grp, c("univ", "junior"), c("University (4-year)", "Junior (vocational) college")))
band <- km %>% group_by(grp) %>% reframe(t = c(time[1], rep(time[-1], each = 2)), lo = head(rep(lo, each = 2), -1), hi = head(rep(hi, each = 2), -1))
fig2 <- ggplot(km, aes(time, surv, colour = grp)) + geom_ribbon(data = band, aes(x = t, ymin = lo, ymax = hi, fill = grp), inherit.aes = FALSE, alpha = .13) +
  geom_step(linewidth = .9) + scale_colour_manual(values = c("#2C5F8A", "#C2703D"), name = NULL) + scale_fill_manual(values = c("#2C5F8A", "#C2703D"), guide = "none") +
  scale_x_continuous(breaks = 0:3, labels = paste0("Wave ", 4:7, "\n(", 2020:2023, ")")) + scale_y_continuous(limits = c(0, 1), labels = scales::percent) +
  labs(x = NULL, y = "Proportion not yet employed") + theme_minimal(base_size = 13) + theme(legend.position = "bottom", panel.grid.minor = element_blank())
ggsave("output/figure2_km.png", fig2, width = 7, height = 5, dpi = 300, bg = "white")
