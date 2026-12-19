# Packages, file locations, and helper functions shared by all scripts.
# Run every script from the repository folder (see README.md).
suppressPackageStartupMessages({
  library(haven); library(dplyr); library(tidyr); library(survival); library(survey); library(ggplot2)
})
options(survey.lonely.psu = "adjust")

# KEEP II files obtained from KRIVET (not included in this repository)
file_panel  <- "data/keep2_waves1_7.sav"           # longitudinal file, Waves 1-7
file_supp   <- "data/keep2_wave4_supplement.sas7bdat" # Wave 4 supplementary survey
file_weight <- "data/keep2_wave4.sav"              # Wave 4 file containing the longitudinal weight
dir.create("output", showWarnings = FALSE)

num   <- function(x) suppressWarnings(as.numeric(x))
valid <- function(x, lo, hi) ifelse(!is.na(x) & x >= lo & x <= hi, x, NA)
star  <- function(p) ifelse(p < .001, "***", ifelse(p < .01, "**", ifelse(p < .05, "*", "")))
alpha <- function(X) { X <- na.omit(as.matrix(X)); k <- ncol(X); k / (k - 1) * (1 - sum(apply(X, 2, var)) / var(rowSums(X))) }
save_csv <- function(x, name) write.csv(x, file.path("output", name), row.names = FALSE, fileEncoding = "UTF-8")

# Survey design: high schools = clusters, high school type = strata, Wave 4 longitudinal weight
make_design <- function(d) svydesign(ids = ~aid, strata = ~stratum, weights = ~wt4, data = d, nest = TRUE)

# Discrete-time hazard model (complementary log-log link) on person-period data
fit_dt <- function(rhs, design) svyglm(as.formula(paste("y ~", rhs)), design = design, family = quasibinomial(link = "cloglog"))

# Hazard ratios with 95% confidence intervals
hr_table <- function(m, label = "") {
  s <- summary(m)$coefficients; ci <- suppressMessages(confint(m))
  data.frame(model = label, term = rownames(s), HR = exp(s[, 1]), lo = exp(ci[, 1]), hi = exp(ci[, 2]), p = s[, ncol(s)], row.names = NULL)
}
wald_p <- function(m, f) as.numeric(regTermTest(m, f, method = "Wald")$p)

# Linear combination of coefficients (normal approximation)
hr_lincom <- function(m, L) {
  b <- coef(m); g <- setNames(rep(0, length(b)), names(b)); g[names(L)] <- L
  est <- sum(g * b); se <- sqrt(drop(t(g) %*% vcov(m) %*% g))
  data.frame(HR = exp(est), lo = exp(est - 1.96 * se), hi = exp(est + 1.96 * se), p = 2 * pnorm(-abs(est / se)))
}
# Minimum detectable hazard ratio at 80% power (two-sided alpha = .05)
min_detectable <- function(m, term) { se <- sqrt(diag(vcov(m)))[[term]]; c(HR_above_1 = exp(2.80 * se), HR_below_1 = exp(-2.80 * se)) }

# Model terms
focal    <- c("ai_threat_z", "human_unique_z", "barriers_z")
baseline <- "period * school_f + gender_f + entry_f + leave_w4"
covs     <- "field + gpa_z + gpa_miss + par_univ + capital + intern + selfeff_z + selfeff_miss"
controls <- paste("left_school +", baseline, "+", covs)
model4   <- paste(paste(focal, collapse = " + "), "+", controls)   # primary model (Model 4)
