# analysis_v2 — step 5: from v1 to v2, one correction at a time (point estimates only), within
# the study population of v2: children aged 12 completed months or less at the interview
# (F2-17; investigator's chat decisions 8-9: everything is reported for this population only).
# Traceability for report_v1_vs_v2.qmd; not part of the manuscript.
# Each step adds one group of corrections to the previous one; the attribution depends on the
# order (corrections interact), which follows the pipeline (outcome/time -> covariates -> weights).
#
# A   v1 code applied to the v1 sample restricted to age <= 12 months: label-matched mother
#     tongue, wealth score with mixed scales, order within multiple birth, v1 weights (wgn_fin),
#     v1 person-month data (b7 = 0 deaths dropped, event at muerte_t - 1), quadratic time.
#     SAEM is not available with survey weights in WeightIt 2.1.0 (H18): complete cases.
#     A0 is the same without survey weights in the PS model (H18 check).
# B   + month-0 deaths, censoring at 12 months, month-0 term (H1, H8; R1-07, F2-10, F2-11)
# C   + mother tongue and parity (H3, H12; F2-14); drops foreign-language mothers kept by v1
# D   + wealth within-round rank (H9; F2-13)
# E   + weights V005 per round (H10; F2-12) = v2 complete cases (checked against the analytic
#     file). The primary analysis then adds multiple imputation (06_mi.R).

source(here::here("analysis_v2", "R", "00_setup.R"))
source(here("analysis_v2", "R", "mest.R"))
suppressPackageStartupMessages({ library(WeightIt); library(rms); library(survey) })

births <- readRDS(file.path(DATA_DIR, "births_all.rds"))

# ---- v1 weights (0_Import_Data.qmd:419-457, reproduced literally) ------------------------
pop <- c(`2016` = 8310107, `2017` = 8310107, `2018` = 8476682, `2019` = 8476682,
         `2020` = 9436445, `2021` = 9436445, `2022` = 9436445)
b1 <- births %>% filter(!is.na(v005)) %>%
  mutate(wgn = v005 / 1e6) %>% group_by(year) %>% mutate(total_sample = sum(wgn)) %>% ungroup() %>%
  mutate(total_pob_peru = pop[as.character(year)], wgdn = wgn * total_pob_peru / total_sample)
total_samp <- sum(unique(b1$total_sample))
total_peru <- sum(sort(unique(b1$total_pob_peru)) * c(2, 2, 3))   # count(total_pob_peru) * c(2, 2, 3)
b1 <- b1 %>% mutate(wgn_fin = wgdn * total_samp / total_peru)

# ---- v1 sample and variables -------------------------------------------------------------
smp_v1 <- readRDS(file.path(DATA_DIR, "sample_v1_replication.rds")) %>% select(year, caseid, midx)
d1 <- b1 %>% semi_join(smp_v1, by = c("year", "caseid", "midx")) %>%
  mutate(
    tto = if_else(exposure == "SIS only", 1, if_else(exposure == "None", 0, NA_real_)),
    v1_etnia = case_when(v131_lab %in% c("CASTELLANO", "Spanish speaker") ~ "Castellano",
                         v131_lab %in% c("Quechua", "QUECHUA") ~ "Quechua",
                         TRUE ~ "Aymara/Otras"),
    v1_numnac = case_when(b0 %in% 0:1 ~ "Solo 1", b0 %in% 2:3 ~ "2 o mas"),   # b0 = 4 -> NA as in v1
    v1_wealth = v191,                                                         # mixed scales (H9)
    year = factor(year))
stopifnot(nrow(d1) == 95644, !anyNA(d1$tto))

# v1 person-month construction (2_analisis_inf_causal_alternative.qmd:94, 420-423)
v1_time <- with(d1, if_else(dead == 1, age_death_m, age_m))
v1_time[v1_time == 0] <- 0.5                         # recoded to 0.5 -> 0 rows after expandRows

# ---- generic point-estimate fitter (24- or 118-cell aggregated hazard model) -------------
fit_point <- function(dat, ps_formula, sw, ps_sw = TRUE, n_rows, event_t, time_model, K_fit) {
  keep <- complete.cases(model.frame(ps_formula, dat, na.action = na.pass))
  dat <- dat[keep, ]; sw <- sw[keep]; n_rows <- n_rows[keep]; event_t <- event_t[keep]
  W <- if (ps_sw) weightit(ps_formula, data = dat, method = "glm", estimand = "ATT", s.weights = sw)
       else weightit(ps_formula, data = dat, method = "glm", estimand = "ATT")
  rw_i <- sw * W$weights
  id <- rep(seq_len(nrow(dat)), n_rows)
  t <- sequence(n_rows) - 1
  y <- as.integer(!is.na(event_t[id]) & t == event_t[id])
  a <- dat$tto[id]
  cell <- a * K_fit + t + 1
  wt <- rowsum(rw_i[id], cell, reorder = TRUE)[, 1]; ev <- rowsum(rw_i[id] * y, cell, reorder = TRUE)[, 1]
  idx <- as.integer(names(wt)); ca <- (idx - 1) %/% K_fit; ct <- (idx - 1) %% K_fit
  Zc <- time_model(ca, ct)
  f <- suppressWarnings(glm.fit(Zc, ev / wt, weights = wt, family = binomial(),
                                control = glm.control(epsilon = 1e-12, maxit = 100)))
  beta <- f$coefficients
  zf <- function(arm, tt) time_model(arm, tt)[1, ]
  V0 <- matrix(0, length(beta), length(beta), dimnames = list(names(beta), names(beta)))
  rk <- risk_delta(beta, V0, zf, 12)
  rk %>% filter(time %in% c(1, 6, 12)) %>%
    transmute(time, risk0_1000 = 1000 * risk0, risk1_1000 = 1000 * risk1, rr = exp(logrr),
              rd_1000 = 1000 * rd) %>%
    mutate(n = nrow(dat), deaths_in_model = sum(y))
}
quad <- function(a, t) cbind(`(Intercept)` = 1, tto = a, t = t, t2 = t^2, `tto:t` = a * t, `tto:t2` = a * t^2)
quad_m0 <- function(a, t) cbind(`(Intercept)` = 1, tto = a, m0 = as.numeric(t == 0), t = t, t2 = t^2,
                                `tto:m0` = a * (t == 0), `tto:t` = a * t, `tto:t2` = a * t^2)

F_V1 <- tto ~ rcs(age, 5) + region + urban + educ + working + v1_etnia + rcs(v1_wealth, 5) +
  marital + year + multiple + v1_numnac + male
F_S2 <- tto ~ rcs(age, 5) + region + urban + educ + working + tongue + rcs(v1_wealth, 5) +
  marital + year + multiple + parity_cat + male
F_V2 <- tto ~ rcs(age, 5) + region + urban + educ + working + tongue + rcs(wealth_rank, 5) +
  marital + year + multiple + parity_cat + male

# v1 time: rows 0..floor(time)-1, event at time-1 (deaths), no censoring, 59 months
n_v1 <- floor(v1_time); ev_v1 <- if_else(d1$dead == 1 & n_v1 >= 1, n_v1 - 1, NA_real_)
# v2 time (F2-11)
n_v2f <- function(dd) with(dd, case_when(dead == 1 & age_death_m <= 11 ~ age_death_m + 1, dead == 1 ~ 12, TRUE ~ pmin(age_m, 12)))
ev_v2f <- function(dd) with(dd, if_else(dead == 1 & age_death_m <= 11, age_death_m, NA_real_))

keep12 <- d1$age_m <= 12
d1 <- d1[keep12, ]; n_v1 <- n_v1[keep12]; ev_v1 <- ev_v1[keep12]

steps <- list()
steps[["A v1 code (PS with survey weights)"]] <-
  fit_point(d1, F_V1, d1$wgn_fin, TRUE, n_v1, ev_v1, quad, 60)
steps[["A0 v1 code (PS without survey weights; H18 check)"]] <-
  fit_point(d1, F_V1, d1$wgn_fin, FALSE, n_v1, ev_v1, quad, 60)
steps[["B + month-0 deaths, censoring at 12, month-0 term (H1, H8)"]] <-
  fit_point(d1, F_V1, d1$wgn_fin, TRUE, n_v2f(d1), ev_v2f(d1), quad_m0, 12)
steps[["C + mother tongue and parity (H3, H12)"]] <-
  fit_point(d1, F_S2, d1$wgn_fin, TRUE, n_v2f(d1), ev_v2f(d1), quad_m0, 12)
steps[["D + wealth within-round rank (H9)"]] <-
  fit_point(d1, F_V2, d1$wgn_fin, TRUE, n_v2f(d1), ev_v2f(d1), quad_m0, 12)
steps[["E + weights V005 per round (H10) = v2 complete cases"]] <-
  fit_point(d1, F_V2, d1$wt_v005, TRUE, n_v2f(d1), ev_v2f(d1), quad_m0, 12)
d2 <- readRDS(file.path(DATA_DIR, "analytic_v2.rds"))
check <- fit_point(d2, F_V2, d2$wt_v005, TRUE, n_v2f(d2), ev_v2f(d2), quad_m0, 12)
stopifnot(max(abs(check$rr - steps[[length(steps)]]$rr)) < 1e-8)   # E reproduces v2 complete cases

dec <- bind_rows(steps, .id = "step")
write_csv(dec, file.path(RES_DIR, "decomposition_v1_to_v2.csv"))
print(dec, n = 50, width = 200)
