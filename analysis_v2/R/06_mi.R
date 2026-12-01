# analysis_v2 — step 6: multiple imputation of the missing PS covariates (mother tongue and
# employment, 2020-2021 telephone questionnaire) — investigator's chat decision 10 (2026-11-30):
# "MI como principal", design bootstrap within each imputation combined with Rubin's rules.
#
# Stage "pilot" (MI_STAGE=pilot): m_pilot imputations with M-estimation (sandwich) variances,
#   to estimate the fraction of missing information (FMI) and the number of imputations needed
#   with von Hippel's two-stage quadratic rule (von Hippel 2020, Sociol Methods Res 49:699-718):
#     m = 1 + (1/2) * (FMI_upper / CV_target)^2,
#   FMI_upper = upper limit of a 95% CI for the FMI (logit scale, SE = sqrt(2 / m_pilot)),
#   CV_target = 0.05 (target coefficient of variation of the SE across imputation runs).
# Stage "main" (MI_STAGE=main): MI_M imputations; in each, point estimate + design bootstrap
#   (F2-16, B_REPS replicates); Rubin's rules with Barnard-Rubin degrees of freedom.
#
# Imputation model (mice): working (logistic) and tongue (polytomous) imputed from all PS
# covariates, exposure, the outcome (death before 12 months), the observed time censored at 12
# months and log survey weight. (The Nelson-Aalen cumulative hazard recommended by White &
# Royston 2009 has a variance of ~1e-6 here and mice drops it as a near-constant predictor, so
# the observed time itself is used; checked: no logged events.)

source(here::here("analysis_v2", "R", "00_setup.R"))
source(here("analysis_v2", "R", "mest.R"))
source(here("analysis_v2", "R", "estimate_fns.R"))
suppressPackageStartupMessages(library(mice))

STAGE <- Sys.getenv("MI_STAGE", unset = "main")
M_PILOT <- 20
MI_M <- as.integer(Sys.getenv("MI_M", unset = "5"))
B_REPS <- as.integer(Sys.getenv("B_REPS", unset = "1000"))
N_CORES <- as.integer(Sys.getenv("N_CORES", unset = max(1, parallel::detectCores() - 1)))

d0 <- readRDS(file.path(DATA_DIR, "sample_v2_before_cc.rds")) %>%
  mutate(year = factor(year), region = factor(region),
         dead12 = as.numeric(dead == 1 & !is.na(age_death_m) & age_death_m <= 11),
         t12 = if_else(dead12 == 1, age_death_m + 0.5, pmin(age_m, 12)),
         log_w = log(wt_v005))

imp_vars <- c("age", "region", "urban", "educ", "working", "tongue", "wealth_rank", "marital",
              "year", "multiple", "parity_cat", "male", "tto", "dead12", "t12", "log_w")
dm <- as.data.frame(d0[, imp_vars]) %>% mutate(working = factor(working))
meth <- make.method(dm); meth[] <- ""
meth["working"] <- "logreg"; meth["tongue"] <- "polyreg"
pred <- make.predictorMatrix(dm)
pred[, ] <- 0; pred[c("working", "tongue"), ] <- 1; diag(pred) <- 0

impute <- function(m, seed) {
  mice(dm, m = m, method = meth, predictorMatrix = pred, maxit = 10, seed = seed, printFlag = FALSE)
}
completed <- function(imp, i) {
  ci <- complete(imp, i)
  d <- d0; d$working <- as.numeric(as.character(ci$working)); d$tongue <- ci$tongue
  d
}

missing_info <- tibble(n = nrow(d0), n_incomplete = sum(is.na(d0$working) | is.na(d0$tongue)),
                       n_2020 = sum((is.na(d0$working) | is.na(d0$tongue)) & d0$year == "2020"),
                       n_2021 = sum((is.na(d0$working) | is.na(d0$tongue)) & d0$year == "2021"))

if (STAGE == "pilot") {
  t0 <- Sys.time()
  imp <- impute(M_PILOT, SEED)
  t_imp <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  stopifnot(is.null(imp$loggedEvents))
  per <- lapply(seq_len(M_PILOT), function(i) {
    A <- build_analysis(completed(imp, i))
    mest_risks(A) %>% mutate(imp = i)
  })
  per <- bind_rows(per)
  pool <- per %>% group_by(time) %>% group_modify(function(x, k) {
    bind_rows(lapply(c("logrr", "rd", "risk0", "risk1"), function(v) {
      r <- rubin(x[[v]], x[[paste0("se_", v)]])
      tibble(measure = v, est = r[["est"]], se = r[["se"]], fmi = r[["fmi"]])
    }))
  }) %>% ungroup()
  vh <- pool %>% filter(time %in% c(1, 12), measure %in% c("logrr", "rd")) %>%
    mutate(fmi_upper = plogis(qlogis(pmax(fmi, 1e-4)) + 1.96 * sqrt(2 / M_PILOT)),
           m_needed = ceiling(1 + 0.5 * (fmi_upper / 0.05)^2))
  write_csv(per, file.path(RES_DIR, "mi_pilot_per_imputation.csv"))
  write_csv(vh, file.path(RES_DIR, "mi_pilot_fmi.csv"))
  write_csv(missing_info %>% mutate(mice_seconds_m20 = round(t_imp)), file.path(RES_DIR, "mi_missing_info.csv"))
  print(vh)
  message("Pilot done.")
}

# Pooling (F2-19): point estimate = mean of the per-imputation estimates (Rubin); 95% CI =
# percentiles of the bootstrap replicates of all imputations pooled ("MI Boot pooled",
# Schomaker & Heumann 2018, Stat Med 37:2252-66), the RR on the log scale. Rubin t intervals
# (bootstrap variance within each imputation, Barnard-Rubin df) are kept as a comparison and give
# the fraction of missing information. Done for the pooled analysis and for each era (F2-22).
pool_one <- function(pp, pb, dfcom) {
  wv <- pb %>% group_by(imp, time) %>%
    summarise(across(c(risk0, risk1, logrr, rd), ~ sd(.x, na.rm = TRUE), .names = "se_{.col}"),
              n_ok = n(), .groups = "drop")
  per <- pp %>% left_join(wv, by = c("imp", "time"))
  rub <- per %>% group_by(time) %>% group_modify(function(x, k) {
    bind_rows(lapply(c("logrr", "rd", "risk0", "risk1"), function(v) {
      r <- rubin(x[[v]], x[[paste0("se_", v)]], df_com = dfcom)
      q <- qt(0.975, r[["df"]])
      tibble(measure = v, est = r[["est"]], se = r[["se"]], df = r[["df"]], fmi = r[["fmi"]],
             lo = r[["est"]] - q * r[["se"]], hi = r[["est"]] + q * r[["se"]])
    }))
  }) %>% ungroup()
  pct <- pb %>% group_by(time) %>%
    summarise(across(c(risk0, risk1, logrr, rd),
                     list(plo = ~ quantile(.x, 0.025, na.rm = TRUE), phi = ~ quantile(.x, 0.975, na.rm = TRUE))),
              skew_logrr = mean((logrr - mean(logrr))^3) / sd(logrr)^3, .groups = "drop")
  wide <- rub %>% select(time, measure, est, lo, hi, se, df, fmi) %>%
    pivot_wider(names_from = measure, values_from = c(est, lo, hi, se, df, fmi), names_glue = "{measure}_{.value}") %>%
    left_join(pct, by = "time") %>%
    transmute(time,
              rubin_rr_lo = exp(logrr_lo), rubin_rr_hi = exp(logrr_hi),
              rubin_rd_lo = rd_lo, rubin_rd_hi = rd_hi,
              logrr_se_rubin = logrr_se, logrr_df, logrr_fmi, rd_fmi,
              risk0 = risk0_est, risk0_lo = risk0_plo, risk0_hi = risk0_phi,
              risk1 = risk1_est, risk1_lo = risk1_plo, risk1_hi = risk1_phi,
              logrr = logrr_est, logrr_lo = logrr_plo, logrr_hi = logrr_phi,
              rd = rd_est, rd_lo = rd_plo, rd_hi = rd_phi,
              rr = exp(logrr), rr_lo = exp(logrr_lo), rr_hi = exp(logrr_hi),
              skew_logrr_boot = skew_logrr)
  list(per = per, wide = wide)
}

# Variance rule F2-21 (fixed before seeing the extended results): M-estimation (sandwich, Rubin)
# only if (1) >= 50 neonatal deaths among the uninsured, (2) |skewness| of the bootstrap log RR at
# 1 month < 0.3, and (3) sandwich and bootstrap SEs of the log RR (Rubin-combined, months 1 and 12)
# differ by < 10 %; otherwise the design bootstrap with pooled-percentile intervals (F2-16, F2-19).
apply_rule <- function(wide_boot, mest_per, n_neo_none, dfcom) {
  mrub <- mest_per %>% group_by(time) %>% group_modify(function(x, k) {
    rl <- rubin(x$logrr, x$se_logrr, df_com = dfcom); rd <- rubin(x$rd, x$se_rd, df_com = dfcom)
    tibble(mest_logrr = rl[["est"]], mest_logrr_se = rl[["se"]], mest_logrr_df = rl[["df"]],
           mest_rd = rd[["est"]], mest_rd_se = rd[["se"]], mest_rd_df = rd[["df"]])
  }) %>% ungroup()
  w <- wide_boot %>% left_join(mrub, by = "time") %>%
    mutate(boot_rr_lo = rr_lo, boot_rr_hi = rr_hi, boot_rd_lo = rd_lo, boot_rd_hi = rd_hi,
           mest_rr_lo = exp(mest_logrr - qt(0.975, mest_logrr_df) * mest_logrr_se),
           mest_rr_hi = exp(mest_logrr + qt(0.975, mest_logrr_df) * mest_logrr_se),
           mest_rd_lo = mest_rd - qt(0.975, mest_rd_df) * mest_rd_se,
           mest_rd_hi = mest_rd + qt(0.975, mest_rd_df) * mest_rd_se)
  se_ratio <- with(w[w$time %in% c(1, 12), ], mest_logrr_se / logrr_se_rubin)
  cond <- tibble(
    c1_neonatal_deaths_uninsured = n_neo_none, c1_ok = isTRUE(n_neo_none >= 50),
    c2_skewness_logrr_m1 = w$skew_logrr_boot[w$time == 1], c2_ok = isTRUE(abs(w$skew_logrr_boot[w$time == 1]) < 0.3),
    c3_se_ratio_m1 = se_ratio[1], c3_se_ratio_m12 = se_ratio[2], c3_ok = isTRUE(all(abs(se_ratio - 1) < 0.10)))
  cond$method <- if (cond$c1_ok && cond$c2_ok && cond$c3_ok) "M-estimation (sandwich) + Rubin" else
    "design bootstrap, pooled-percentile intervals"
  if (startsWith(cond$method, "M-est")) {
    w <- w %>% mutate(rr_lo = mest_rr_lo, rr_hi = mest_rr_hi, rd_lo = mest_rd_lo, rd_hi = mest_rd_hi,
                      logrr_lo = log(rr_lo), logrr_hi = log(rr_hi))
  }
  list(wide = w %>% mutate(ci_method = cond$method), cond = cond)
}

pool_mi <- function(per_point, per_boot, dfcom, mest_per = NULL, n_neo_none = NA) {
  res <- lapply(split(seq_len(nrow(per_point)), per_point$analysis), function(ix) {
    a <- per_point$analysis[ix[1]]
    pool_one(per_point[ix, ], per_boot[per_boot$analysis == a, ], dfcom)
  })
  per <- bind_rows(lapply(names(res), function(a) res[[a]]$per %>% mutate(analysis = a)))
  write_csv(per, file.path(RES_DIR, "mi_per_imputation.csv"))
  main <- res[["pooled"]]$wide
  if (!is.null(mest_per)) {
    r <- apply_rule(main, mest_per, n_neo_none, dfcom)
    main <- r$wide
    write_csv(r$cond, file.path(RES_DIR, "variance_rule_F2-21.csv"))
  }
  write_csv(main, file.path(RES_DIR, "effects_v2_mi.csv"))
  eras <- bind_rows(lapply(setdiff(names(res), "pooled"), function(a) res[[a]]$wide %>% mutate(era = a)))
  if (nrow(eras)) write_csv(eras, file.path(RES_DIR, "effects_v2_mi_by_era.csv"))
  invisible(main)
}

n_neo_none <- sum(d0$tto == 0 & d0$dead == 1 & !is.na(d0$age_death_m) & d0$age_death_m == 0)

if (STAGE == "pool") {   # re-pool from the saved replicates without refitting
  per_point <- readRDS(file.path(DATA_DIR, "mi_point_estimates.rds"))
  per_boot <- readRDS(file.path(DATA_DIR, "mi_bootstrap_replicates.rds"))
  mest_per <- readRDS(file.path(DATA_DIR, "mi_mest_per_imputation.rds"))
  pool_mi(per_point, per_boot, read_csv(file.path(RES_DIR, "mi_info.csv"), show_col_types = FALSE)$df_complete,
          mest_per, n_neo_none)
  message("MI re-pooled from saved replicates.")
}

if (STAGE == "main") {
  imp <- impute(MI_M, SEED)
  stopifnot(is.null(imp$loggedEvents))
  saveRDS(imp, file.path(DATA_DIR, "mice_main.rds"))
  cl <- make_cluster(N_CORES)
  per_point <- list(); per_boot <- list(); mest_per <- list(); minutes <- numeric(MI_M); dfcom <- NA
  for (i in seq_len(MI_M)) {
    A <- build_analysis(completed(imp, i)); E <- build_eras(A$d)
    per_point[[i]] <- fit_all(A, E, A$d$wt_v005) %>% mutate(imp = i)
    if (i == 1) saveRDS(fit_once(A, A$d$wt_v005)$W, file.path(DATA_DIR, "weightit_v2_mi1.rds"))
    mest_per[[i]] <- mest_risks(A) %>% mutate(imp = i)
    bb <- run_boot(A, B_REPS, SEED + i, cl, label = paste0("imputation ", i, " bootstrap"), E = E)
    per_boot[[i]] <- bb$boot %>% mutate(imp = i)
    minutes[i] <- bb$minutes
    dfcom <- length(unique(A$d$psu)) - length(unique(bb$strata$strata))
  }
  parallel::stopCluster(cl)
  per_point <- bind_rows(per_point); per_boot <- bind_rows(per_boot); mest_per <- bind_rows(mest_per)
  saveRDS(per_boot, file.path(DATA_DIR, "mi_bootstrap_replicates.rds"))
  saveRDS(per_point, file.path(DATA_DIR, "mi_point_estimates.rds"))
  saveRDS(mest_per, file.path(DATA_DIR, "mi_mest_per_imputation.rds"))
  pb <- per_boot[per_boot$analysis == "pooled", ]
  write_csv(missing_info %>% mutate(m = MI_M, B_per_imputation = B_REPS,
                                    successful = paste(tapply(pb$rep, pb$imp, function(x) length(unique(x))), collapse = ";"),
                                    minutes_total = round(sum(minutes), 1), df_complete = dfcom, seed = SEED),
            file.path(RES_DIR, "mi_info.csv"))
  pool_mi(per_point, per_boot, dfcom, mest_per, n_neo_none)
  saveRDS(build_analysis(completed(imp, 1))$d, file.path(DATA_DIR, "analytic_v2_mi1.rds"))
  message("MI main done: m = ", MI_M, ", B = ", B_REPS, ", ", round(sum(minutes), 1), " min")
}
