# Wave-specific hazard ratios of each focal predictor and Wald tests of variation across waves (Section 3.2).
source("00_setup.R"); des <- make_design(readRDS("output/analysis_data.rds")$pp)
out <- bind_rows(parallel::mclapply(focal, function(v) {
  m <- fit_dt(paste(model4, "+", paste0(v, ":period")), des); w <- wald_p(m, as.formula(paste0("~", v, ":period"))); nm <- names(coef(m))
  bind_rows(lapply(1:3, function(k) { tt <- c(v, if (k > 1) intersect(nm, c(paste0(v, ":period", k), paste0("period", k, ":", v))))
    cbind(predictor = v, wave = k + 4, hr_lincom(m, setNames(rep(1, length(tt)), tt)), wald_p = w) }))
}, mc.cores = if (.Platform$OS.type == "windows") 1 else 3))
save_csv(out, "wave_specific_HRs.csv")
