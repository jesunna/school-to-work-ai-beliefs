# Builds the analytic sample (N = 1,816; 782 events) and the person-period file (4,301 person-waves).
source("00_setup.R")
long <- read_sav(file_panel)
supp <- read_sas(file_supp)
wt4  <- read_sav(file_weight, col_select = c("Y16SID", "Y20_WT")) %>% zap_labels() %>% transmute(pid = num(Y16SID), wt4 = Y20_WT)

# ---- Eligibility at Wave 4 ----
# Not employed, not searching because currently enrolled, and enrolled in or on leave from college/university
# (education codes: 4/5 = junior college enrolled/on leave; 8/9 = university enrolled/on leave)
w4_all <- long %>% filter(WAVE == 4)
elig <- w4_all %>% filter(L07J301001 == 2, L07J401004 == 1) %>% mutate(edu4 = num(L07E101004)) %>%
  filter(edu4 %in% c(4, 5, 8, 9)) %>%
  transmute(pid = num(Y16SID), aid = num(Y16AID), gender = num(GENDER),
            school_f = factor(ifelse(edu4 %in% 4:5, "junior", "univ"), levels = c("univ", "junior")),
            leave_w4 = as.integer(edu4 %in% c(5, 9)))

# ---- Focal predictors (Wave 4 supplementary survey) ----
focal_raw <- data.frame(pid = num(supp$Y16SID),
                        sapply(supp[, paste0("A_Q22A", 1:4)], num),
                        human_unique = num(supp$A_Q23A3), barriers = num(supp$A_Q08A05))
focal_raw$ai_threat <- rowMeans(focal_raw[, paste0("A_Q22A", 1:4)], na.rm = TRUE)

# ---- Sampling stratum (high school type) and year of college entry ----
hs <- long %>% filter(WAVE == 1) %>% transmute(pid = num(Y16SID), hs_type = num(L07H101002))
stratum_of <- function(h) factor(case_when(h %in% 1:2 ~ "general", h == 3 ~ "vocational", h == 8 ~ "meister", TRUE ~ "special"))
entry <- long %>% filter(WAVE %in% 2:4) %>% transmute(pid = num(Y16SID), wave = num(WAVE), e = num(L07U102008)) %>% filter(e > 0) %>%
  group_by(pid) %>% summarise(entry_raw = first(e[order(wave)]), .groups = "drop") %>%
  mutate(entry_f = relevel(factor(2017 + (entry_raw - 1) %/% 2, levels = 2017:2019), ref = "2018"))

# ---- Follow-up status, Waves 5-7 ----
# Event: any employment except wage jobs that respondents identified as arbeit
# Active duty: military service given as the reason for not searching, or enlistment/discharge dates covering the survey month
fu <- long %>% filter(WAVE %in% 5:7) %>%
  transmute(pid = num(Y16SID), wave = num(WAVE), edu = num(L07E101004),
            employed = num(L07J301001) == 1, arbeit = num(L07J301003) == 1 & num(L07J302023) == 1,
            ym = (2016 + wave) * 100 + 6,
            active_duty = (num(L07J401004) %in% 13) |
              (num(L07M101002) > 0 & num(L07M101002) <= ym &
                 (num(L07M101003) <= 0 | is.na(num(L07M101003)) | num(L07M101003) >= ym))) %>%
  mutate(first_job = employed & !arbeit, left_school = !(edu %in% c(4, 5, 8, 9, 13, 14, 18, 19)))

# Time in annual waves; respondents are censored at the wave of active duty or at the last wave before the first missed wave
make_surv <- function(ids) {
  f <- fu %>% filter(pid %in% ids)
  bind_rows(lapply(split(f, f$pid), function(d) {
    t <- 0; ev <- 0; reason <- "not employed by Wave 7"
    for (w in 5:7) {
      r <- d[d$wave == w, ]
      if (nrow(r) == 0) { reason <- "attrition"; break }
      t <- w - 4
      if (isTRUE(r$active_duty)) { reason <- "military"; break }
      if (isTRUE(r$first_job)) { ev <- 1; reason <- "event"; break }
    }
    data.frame(pid = d$pid[1], time = t, event = ev, reason = reason)
  }))
}

# ---- Covariates ----
field <- long %>% filter(WAVE %in% 3:7) %>% transmute(pid = num(Y16SID), wave = num(WAVE), v = valid(num(L07U102003), 1, 7)) %>%
  filter(!is.na(v)) %>% arrange(pid, wave) %>% group_by(pid) %>% summarise(v = first(v), .groups = "drop") %>%
  transmute(pid, field = c("Humanities", "Social", "Education", "Engineering", "Natural", "Medicine", "Arts")[v])
vars <- c("L07U104003", "L07U105003", "L07F104021", "L07F104051", "L07U108015")
at_wave <- function(w, v) long %>% filter(WAVE == w) %>% transmute(pid = num(Y16SID), across(all_of(v), num))
c3 <- at_wave(3, vars); names(c3)[-1] <- paste0(vars, "_3")
c4 <- at_wave(4, c(vars, "L07F101024", paste0("L07G10100", c(1, 2, 4, 5))))
row_mean <- function(...) { m <- rowMeans(cbind(...), na.rm = TRUE); ifelse(is.nan(m), NA, m) }
cov_data <- c4 %>% left_join(c3, by = "pid") %>% mutate(
  # Mean of the two semester GPAs reported at Wave 4 (Wave 3 if missing)
  gpa = coalesce(row_mean(valid(L07U104003, 0.01, 4.5), valid(L07U105003, 0.01, 4.5)),
                 row_mean(valid(L07U104003_3, 0.01, 4.5), valid(L07U105003_3, 0.01, 4.5))),
  # At least one parent with a four-year degree (codes 6-8)
  par_edu = pmax(coalesce(valid(L07F104021, 1, 8), valid(L07F104021_3, 1, 8)),
                 coalesce(valid(L07F104051, 1, 8), valid(L07F104051_3, 1, 8)), na.rm = TRUE),
  par_univ = factor(case_when(is.na(par_edu) ~ "missing", par_edu >= 6 ~ "yes", TRUE ~ "no"), levels = c("no", "yes", "missing")),
  # Seoul (1), Incheon (4), Gyeonggi (8)
  capital = factor(case_when(is.na(valid(L07F101024, 1, 18)) ~ "missing", L07F101024 %in% c(1, 4, 8) ~ "yes", TRUE ~ "no"), levels = c("no", "yes", "missing")),
  intern = factor(case_when(L07U108015 == 1 | L07U108015_3 == 1 ~ "yes", L07U108015 == 2 | L07U108015_3 == 2 ~ "no", TRUE ~ "missing"), levels = c("no", "yes", "missing")),
  across(paste0("L07G10100", c(1, 2, 4, 5)), ~ valid(.x, 1, 5), .names = "se_{.col}"),
  # General self-efficacy (proxy): mean of four self-evaluation items
  selfeff = row_mean(se_L07G101001, se_L07G101002, se_L07G101004, se_L07G101005)) %>%
  select(pid, gpa, par_univ, capital, intern, selfeff, starts_with("se_"))

# ---- Analytic sample ----
complete_supp <- elig %>% inner_join(focal_raw, by = "pid") %>% filter(!is.na(ai_threat), !is.na(human_unique), !is.na(barriers))
df <- complete_supp %>% left_join(hs, by = "pid") %>% left_join(entry, by = "pid") %>% mutate(stratum = stratum_of(hs_type)) %>%
  left_join(make_surv(complete_supp$pid), by = "pid") %>% filter(!is.na(time), time > 0) %>%
  left_join(wt4, by = "pid") %>% filter(!is.na(wt4)) %>% left_join(field, by = "pid") %>% left_join(cov_data, by = "pid") %>%
  mutate(gender_f = factor(gender, labels = c("male", "female")),
         field = factor(coalesce(field, "missing"), levels = c("Social", "Humanities", "Education", "Engineering", "Natural", "Medicine", "Arts", "missing")),
         gpa_miss = as.integer(is.na(gpa)), selfeff_miss = as.integer(is.na(selfeff)),
         gpa_i = coalesce(gpa, mean(gpa, na.rm = TRUE)), selfeff_i = coalesce(selfeff, mean(selfeff, na.rm = TRUE)),
         ai_threat_z = as.numeric(scale(ai_threat)), human_unique_z = as.numeric(scale(human_unique)), barriers_z = as.numeric(scale(barriers)),
         gpa_z = as.numeric(scale(gpa_i)), selfeff_z = as.numeric(scale(selfeff_i)))

# ---- Person-period file ----
pp <- df %>% mutate(t_obs = time) %>% uncount(time, .id = "period") %>%
  mutate(wave = period + 4, y = as.integer(event == 1 & period == t_obs)) %>%
  left_join(fu %>% select(pid, wave, left_school), by = c("pid", "wave")) %>%
  mutate(left_school = as.integer(left_school), period = factor(period))

cat("Eligible:", nrow(elig), "| complete supplement:", nrow(complete_supp), "| analytic sample:", nrow(df),
    "| events:", sum(df$event), "| person-waves:", nrow(pp), "\n")
stopifnot(nrow(elig) == 2045, nrow(complete_supp) == 1925, nrow(df) == 1816, sum(df$event) == 782, nrow(pp) == 4301)

# All Wave 4 respondents (for the subpopulation check) and eligible respondents (for Table S2)
w4_design <- w4_all %>% transmute(pid = num(Y16SID), aid = num(Y16AID)) %>% left_join(wt4, by = "pid") %>% left_join(hs, by = "pid") %>%
  filter(!is.na(wt4)) %>% mutate(stratum = stratum_of(hs_type))
elig <- elig %>% left_join(focal_raw, by = "pid") %>% left_join(entry, by = "pid") %>% left_join(cov_data, by = "pid") %>% mutate(included = pid %in% df$pid)
first_left <- fu %>% filter(pid %in% df$pid, left_school) %>% group_by(pid) %>% summarise(w_left = min(wave), .groups = "drop")
saveRDS(list(df = df, pp = pp, elig = elig, w4_design = w4_design, first_left = first_left), "output/analysis_data.rds")
