# analysis_v2 — step 3: propensity score, IPW pooled logistic hazard model, cumulative risks,
# RR and RD at months 1-12, and design-bootstrap confidence intervals.
#
# Decisions implemented:
#   F2-09 complete cases (replaces the MI rule of F2-02); SAEM removed (H18)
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
suppressPackageStartupMessages({ library(WeightIt); library(rms); library(survey) })

B_REPS <- as.integer(Sys.getenv("B_REPS", unset = "1000"))
N_CORES <- as.integer(Sys.getenv("N_CORES", unset = max(1, parallel::detectCores() - 1)))
K <- 12

PS_FORMULA <- tto ~ rcs(age, 5) + region + urban + educ + working + tongue + rcs(wealth_rank, 5) +
  marital + year + multiple + parity_cat + male

d <- readRDS(file.path(DATA_DIR, "sample_v2_before_cc.rds")) %>%
  filter(!is.na(tongue), !is.na(working)) %>%                       # F2-09 complete cases
  mutate(year = factor(year), id = row_number())
saveRDS(d, file.path(DATA_DIR, "analytic_v2.rds"))

# ---- person-month data (F2-11) -----------------------------------------------------------
n_months <- with(d, case_when(dead == 1 & age_death_m <= 11 ~ age_death_m + 1,
                              dead == 1 ~ 12,
                              TRUE ~ pmin(age_m, 12)))
event_month <- with(d, if_else(dead == 1 & age_death_m <= 11, age_death_m, NA_real_))
pm <- tibble(id = rep(d$id, n_months)) %>%
  group_by(id) %>% mutate(t = row_number() - 1L) %>% ungroup() %>%
  mutate(y = as.integer(!is.na(event_month[id]) & t == event_month[id]),
         tto = d$tto[id])
pm_design <- function(tto, t) {
  cbind(`(Intercept)` = 1, tto = tto, m0 = as.numeric(t == 0), t = t, t2 = t^2,
        `tto:m0` = tto * (t == 0), `tto:t` = tto * t, `tto:t2` = tto * t^2)
}
Z <- pm_design(pm$tto, pm$t)
zfun <- function(arm, t) pm_design(arm, t)[1, ]

events <- pm %>% group_by(t) %>% summarise(at_risk = n(), deaths = sum(y))
write_csv(events, file.path(RES_DIR, "events_by_month_pooled.csv"))
pm_summary <- tibble(children = nrow(d), person_months = nrow(pm), deaths_0_11 = sum(pm$y),
                     neonatal_deaths = sum(pm$y[pm$t == 0]),
                     children_no_rows = sum(n_months == 0))
write_csv(pm_summary, file.path(RES_DIR, "person_month_summary.csv"))

# ---- one fit (used for the point estimate and inside each bootstrap replicate) -----------
# The hazard model only has treatment and time terms, so the weighted sums of person-months and
# of deaths in each of the 24 (arm x month) cells are sufficient statistics: the weighted MLE on
# these 24 cells is identical to the weighted MLE on the ~1 million person-month rows (checked
# below against the full-data fit).
cell <- pm$tto * K + pm$t + 1                      # 1..24
cell_tto <- rep(0:1, each = K); cell_t <- rep(0:(K - 1), 2)
Zc <- pm_design(cell_tto, cell_t)

fit_hazard <- function(rw) {
  wt <- rowsum(rw, cell, reorder = TRUE)[, 1]
  ev <- rowsum(rw * pm$y, cell, reorder = TRUE)[, 1]
  idx <- as.integer(names(wt))
  f <- suppressWarnings(glm.fit(Zc[idx, , drop = FALSE], ev / wt, weights = wt, family = binomial(),
                                control = glm.control(epsilon = 1e-12, maxit = 100)))
  f
}

fit_once <- function(sw) {
  dd <- d; dd$sw <- sw
  keep <- sw > 0
  W <- weightit(PS_FORMULA, data = dd[keep, ], method = "glm", estimand = "ATT", s.weights = "sw")
  w <- numeric(nrow(dd)); w[keep] <- W$weights
  rw <- (sw * w)[pm$id]
  f <- fit_hazard(rw)
  beta <- f$coefficients
  V0 <- matrix(0, length(beta), length(beta), dimnames = list(names(beta), names(beta)))
  rk <- risk_delta(beta, V0, zfun, K)
  list(est = rk %>% select(time, risk0, risk1, logrr, rd), W = W, beta = beta, rw = rw,
       converged = f$converged)
}

point <- fit_once(d$wt_v005)
stopifnot(point$converged)
full <- suppressWarnings(glm.fit(Z, pm$y, weights = point$rw, family = binomial(),
                                 control = glm.control(epsilon = 1e-12, maxit = 100)))
agg_check <- max(abs(full$coefficients - point$beta))
stopifnot(agg_check < 1e-6)
write_csv(tibble(check = "hazard model: 24-cell aggregated vs person-month fit (max abs coef diff)",
                 value = agg_check), file.path(RES_DIR, "validation_aggregation.csv"))
saveRDS(point$W, file.path(DATA_DIR, "weightit_v2.rds"))

# point estimate alone (always written; B_REPS = 0 stops here, before any resampling)
write_csv(point$est %>% mutate(rr = exp(logrr)), file.path(RES_DIR, "effects_v2_point.csv"))

if (B_REPS > 0) {
  # ---- design bootstrap (F2-16) ------------------------------------------------------------
  # surveybootstrap::rescaled.bootstrap.sample: Rao-Wu rescaled bootstrap, m_h = n_h - 1 PSUs
  # drawn with replacement within each stratum; weight x n_h/(n_h - 1) x times drawn. The
  # replicate weights are built exactly as surveybootstrap::bootstrap.estimates() does
  # (weights[index] * weight.scale); the estimator is then run in parallel. Strata for the
  # bootstrap: year x department x area (an exact grouping of the V022 strata; no stratum with a
  # single PSU in the 0-59-month sample, which would give n_h/(n_h - 1) = 1/0; see below).
  suppressPackageStartupMessages(library(surveybootstrap))
  d$strata_boot <- paste(d$year, d$region, d$urban, sep = "-")
  # A stratum with a single PSU (n_h = 1) is merged with the other-area stratum of the same year
  # and department (standard collapsing); in the analytic sample this affects 1 stratum (1 child).
  npsu <- tapply(d$psu, d$strata_boot, function(x) length(unique(x)))
  single <- d$strata_boot %in% names(npsu)[npsu == 1]
  d$strata_boot[single] <- paste(d$year, d$region, 1 - d$urban, sep = "-")[single]
  write_csv(tibble(singleton_strata_merged = sum(npsu == 1), children_affected = sum(single)),
            file.path(RES_DIR, "bootstrap_strata_collapse.csv"))
  stopifnot(min(tapply(d$psu, d$strata_boot, function(x) length(unique(x)))) >= 2)
  CHUNK <- 50
  cl <- parallel::makeCluster(N_CORES)
  parallel::clusterExport(cl, c("d", "pm", "Z", "Zc", "cell", "zfun", "pm_design", "fit_once",
                                "fit_hazard", "PS_FORMULA", "risk_delta", "expit", "K"))
  invisible(parallel::clusterEvalQ(cl, suppressPackageStartupMessages({
    library(WeightIt); library(rms); library(dplyr) })))
  set.seed(SEED)
  t0 <- Sys.time()
  boot <- list()
  for (start in seq(1, B_REPS, by = CHUNK)) {
    nb <- min(CHUNK, B_REPS - start + 1)
    reps <- rescaled.bootstrap.sample(survey.data = d, survey.design = ~ psu + strata(strata_boot),
                                      num.reps = nb)
    sw_mat <- sapply(reps, function(r) {
      sw <- numeric(nrow(d))
      sw[r$index] <- d$wt_v005[r$index] * r$weight.scale
      sw
    })
    res_chunk <- parallel::parLapply(cl, seq_len(nb), function(j, sw_mat, start) {
      out <- tryCatch(fit_once(sw_mat[, j])$est, error = function(e) NULL)
      if (!is.null(out)) out$rep <- start + j - 1
      out
    }, sw_mat = sw_mat, start = start)
    boot <- c(boot, res_chunk)
    message("bootstrap: ", start + nb - 1, "/", B_REPS, " (",
            round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), " min)")
  }
  parallel::stopCluster(cl)
  boot_time <- as.numeric(difftime(Sys.time(), t0, units = "mins"))
  boot <- bind_rows(boot)
  n_ok <- n_distinct(boot$rep)
  saveRDS(boot, file.path(DATA_DIR, "bootstrap_replicates.rds"))

  ci <- boot %>% group_by(time) %>%
    summarise(across(c(risk0, risk1, logrr, rd),
                     list(lo = ~ quantile(.x, 0.025, na.rm = TRUE), hi = ~ quantile(.x, 0.975, na.rm = TRUE),
                          se = ~ sd(.x, na.rm = TRUE))))

  res <- point$est %>% left_join(ci, by = "time") %>%
    mutate(rr = exp(logrr), rr_lo = exp(logrr_lo), rr_hi = exp(logrr_hi))
  write_csv(res, file.path(RES_DIR, "effects_v2_full.csv"))
  write_csv(tibble(B = B_REPS, successful = n_ok, minutes = round(boot_time, 1), cores = N_CORES,
                   type = "Rao-Wu rescaled, surveybootstrap::rescaled.bootstrap.sample",
                   strata = "year x department x area", psu = "year-V001", seed = SEED),
            file.path(RES_DIR, "bootstrap_info.csv"))

}

# ---- M-estimation, reported only as a comparison in the supplement ------------------------
X <- model.matrix(PS_FORMULA, data = d)
ps_glm <- suppressWarnings(glm.fit(X, d$tto, weights = d$wt_v005, family = binomial()))
mm <- mest_fit(list(X = X, A = d$tto, s = d$wt_v005, alpha = ps_glm$coefficients),
               pm$id, pm$y, Z, d$psu)
mrisk <- risk_delta(mm$beta, mm$vcov_beta, zfun, K)
write_csv(mrisk, file.path(RES_DIR, "effects_v2_mestimation.csv"))

# ---- sensitivity: weighted Kaplan-Meier-type estimate without functional form (F2-10) -----
w_att <- point$W$weights
km <- pm %>% mutate(w = (d$wt_v005 * w_att)[id]) %>% group_by(tto, t) %>%
  summarise(h = sum(w * y) / sum(w), .groups = "drop") %>% group_by(tto) %>% arrange(t) %>%
  mutate(risk = 1 - cumprod(1 - h), time = t + 1) %>% ungroup() %>%
  select(tto, time, risk) %>% pivot_wider(names_from = tto, values_from = risk, names_prefix = "km_risk")
write_csv(km, file.path(RES_DIR, "km_weighted_v2.csv"))
message("Done: B = ", B_REPS, if (B_REPS > 0) paste0(" (", n_ok, " ok) in ", round(boot_time, 1), " min") else " (point estimate only)")
