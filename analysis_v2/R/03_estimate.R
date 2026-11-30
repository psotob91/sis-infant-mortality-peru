# analysis_v2 — step 3: COMPLETE-CASE analysis (sensitivity analysis since the investigator's
# chat decision 10 made multiple imputation the primary analysis, 06_mi.R): propensity score,
# IPW pooled logistic hazard model, cumulative risks, RR and RD at months 1-12, design-bootstrap
# confidence intervals. Functions in estimate_fns.R.
#
# Decisions implemented:
#   F2-09 complete cases (now the sensitivity analysis; decision 10: MI primary); SAEM removed (H18)
#   F2-12 weights V005/1e6 per round, no de-normalisation (H10)
#   F2-13 wealth = within-round weighted percentile of V191, rcs(5) (H9)
#   F2-14 mother tongue 3 categories, parity 1/2/3/4+ (H3, H12)
#   F2-11 person-month construction; death at b7 = k <= 11 -> event in month k; administrative
#         censoring at 12 months (b7 >= 12 censored); living child of a completed months
#         contributes months 0..min(a,12)-1 (R1-07, H1)
#   F2-10 logit h(t) = tto x [1{t = 0} + t + t^2], t = 0..11 (H8)
#   F2-16 Rao-Wu rescaled design bootstrap (surveybootstrap::rescaled.bootstrap.sample), PSU
#         within strata, B replicates; PS and hazard model re-estimated in every replicate;
#         percentile CIs (H4, H6, H7, H11)
#   ATT weights from WeightIt::weightit (logit, survey weights as s.weights). stabilize is not
#   used: with a hazard model fully interacted with treatment, a constant rescaling of the
#   control weights does not change any estimate.

source(here::here("analysis_v2", "R", "00_setup.R"))
source(here("analysis_v2", "R", "mest.R"))
source(here("analysis_v2", "R", "estimate_fns.R"))
suppressPackageStartupMessages(library(survey))

B_REPS <- as.integer(Sys.getenv("B_REPS", unset = "1000"))
N_CORES <- as.integer(Sys.getenv("N_CORES", unset = max(1, parallel::detectCores() - 1)))

d <- readRDS(file.path(DATA_DIR, "sample_v2_before_cc.rds")) %>%
  filter(!is.na(tongue), !is.na(working)) %>%                       # complete cases
  mutate(year = factor(year))
A <- build_analysis(d)
d <- A$d; pm <- A$pm
saveRDS(d, file.path(DATA_DIR, "analytic_v2.rds"))

events <- pm %>% group_by(t) %>% summarise(at_risk = n(), deaths = sum(y))
write_csv(events, file.path(RES_DIR, "events_by_month_pooled.csv"))
pm_summary <- tibble(children = nrow(d), person_months = nrow(pm), deaths_0_11 = sum(pm$y),
                     neonatal_deaths = sum(pm$y[pm$t == 0]),
                     children_no_rows = sum(A$n_months == 0))
write_csv(pm_summary, file.path(RES_DIR, "person_month_summary.csv"))

# ---- point estimate; check that the 24-cell fit equals the person-month fit ---------------
point <- fit_once(A, d$wt_v005)
stopifnot(point$converged)
Z <- pm_design(pm$tto, pm$t)
full <- suppressWarnings(glm.fit(Z, pm$y, weights = point$rw, family = binomial(),
                                 control = glm.control(epsilon = 1e-12, maxit = 100)))
agg_check <- max(abs(full$coefficients - point$beta))
stopifnot(agg_check < 1e-6)
write_csv(tibble(check = "hazard model: 24-cell aggregated vs person-month fit (max abs coef diff)",
                 value = agg_check), file.path(RES_DIR, "validation_aggregation.csv"))
saveRDS(point$W, file.path(DATA_DIR, "weightit_v2.rds"))
write_csv(point$est %>% mutate(rr = exp(logrr)), file.path(RES_DIR, "effects_v2_point.csv"))

if (B_REPS > 0) {
  cl <- make_cluster(N_CORES)
  bb <- run_boot(A, B_REPS, SEED, cl)
  parallel::stopCluster(cl)
  boot <- bb$boot
  n_ok <- n_distinct(boot$rep)
  saveRDS(boot, file.path(DATA_DIR, "bootstrap_replicates.rds"))
  write_csv(tibble(singleton_strata_merged = bb$strata$merged, children_affected = bb$strata$children),
            file.path(RES_DIR, "bootstrap_strata_collapse.csv"))
  ci <- boot %>% group_by(time) %>%
    summarise(across(c(risk0, risk1, logrr, rd),
                     list(lo = ~ quantile(.x, 0.025, na.rm = TRUE), hi = ~ quantile(.x, 0.975, na.rm = TRUE),
                          se = ~ sd(.x, na.rm = TRUE))))
  res <- point$est %>% left_join(ci, by = "time") %>%
    mutate(rr = exp(logrr), rr_lo = exp(logrr_lo), rr_hi = exp(logrr_hi))
  write_csv(res, file.path(RES_DIR, "effects_v2_full.csv"))
  write_csv(tibble(B = B_REPS, successful = n_ok, minutes = round(bb$minutes, 1), cores = N_CORES,
                   type = "Rao-Wu rescaled, surveybootstrap::rescaled.bootstrap.sample",
                   strata = "year x department x area", psu = "year-V001", seed = SEED),
            file.path(RES_DIR, "bootstrap_info.csv"))
}

# ---- M-estimation, reported only as a comparison in the supplement ------------------------
write_csv(mest_risks(A), file.path(RES_DIR, "effects_v2_mestimation.csv"))

# ---- weighted life table without functional form (F2-10 diagnostic) ----------------------
w_att <- point$W$weights
km <- pm %>% mutate(w = (d$wt_v005 * w_att)[id]) %>% group_by(tto, t) %>%
  summarise(h = sum(w * y) / sum(w), .groups = "drop") %>% group_by(tto) %>% arrange(t) %>%
  mutate(risk = 1 - cumprod(1 - h), time = t + 1) %>% ungroup() %>%
  select(tto, time, risk) %>% pivot_wider(names_from = tto, values_from = risk, names_prefix = "km_risk")
write_csv(km, file.path(RES_DIR, "km_weighted_v2.csv"))
message("Done (complete cases): B = ", B_REPS)
