# analysis_v2 — estimation functions shared by the complete-case analysis (03_estimate.R) and
# the multiple-imputation analysis (06_mi.R). Sourced after 00_setup.R and mest.R.
#
#   F2-11 person-month construction; death at b7 = k <= 11 -> event in month k; administrative
#         censoring at 12 months; living child of a completed months -> months 0..min(a,12)-1
#   F2-10 logit h(t) = tto x [1{t = 0} + t + t^2], t = 0..11
#   F2-12/F2-13/F2-14 PS covariates; survey weights V005/1e6 as s.weights; ATT weights
#   F2-16 Rao-Wu rescaled design bootstrap (surveybootstrap::rescaled.bootstrap.sample)

suppressPackageStartupMessages({ library(WeightIt); library(rms) })

K <- 12
PS_FORMULA <- tto ~ rcs(age, 5) + region + urban + educ + working + tongue + rcs(wealth_rank, 5) +
  marital + year + multiple + parity_cat + male

pm_design <- function(tto, t) {
  cbind(`(Intercept)` = 1, tto = tto, m0 = as.numeric(t == 0), t = t, t2 = t^2,
        `tto:m0` = tto * (t == 0), `tto:t` = tto * t, `tto:t2` = tto * t^2)
}
zfun <- function(arm, t) pm_design(arm, t)[1, ]
Zc <- pm_design(rep(0:1, each = K), rep(0:(K - 1), 2))      # the 24 arm x month cells

# Person-month structure for an analytic data set (one row per child).
build_analysis <- function(d) {
  d <- droplevels(d)                      # e.g. year levels absent from an era subset
  d$id <- seq_len(nrow(d))
  n_months <- with(d, case_when(dead == 1 & age_death_m <= 11 ~ age_death_m + 1,
                                dead == 1 ~ 12, TRUE ~ pmin(age_m, 12)))
  event_month <- with(d, if_else(dead == 1 & age_death_m <= 11, age_death_m, NA_real_))
  id <- rep(d$id, n_months)
  t <- sequence(n_months) - 1L
  y <- as.integer(!is.na(event_month[id]) & t == event_month[id])
  tto <- d$tto[id]
  list(d = d, pm = tibble(id = id, t = t, y = y, tto = tto), cell = tto * K + t + 1,
       n_months = n_months)
}

# Weighted pooled logistic model on the 24 cells (sufficient statistics; identical estimates to
# the person-month fit, checked in 03_estimate.R).
fit_hazard <- function(A, rw) {
  wt <- rowsum(rw, A$cell, reorder = TRUE)[, 1]
  ev <- rowsum(rw * A$pm$y, A$cell, reorder = TRUE)[, 1]
  idx <- as.integer(names(wt))
  suppressWarnings(glm.fit(Zc[idx, , drop = FALSE], ev / wt, weights = wt, family = binomial(),
                           control = glm.control(epsilon = 1e-12, maxit = 100)))
}

# One fit with sampling weights sw (survey weights, or bootstrap replicate weights).
fit_once <- function(A, sw) {
  dd <- A$d; dd$sw <- sw
  keep <- sw > 0
  W <- weightit(PS_FORMULA, data = dd[keep, ], method = "glm", estimand = "ATT", s.weights = "sw")
  w <- numeric(nrow(dd)); w[keep] <- W$weights
  rw <- (sw * w)[A$pm$id]
  f <- fit_hazard(A, rw)
  beta <- f$coefficients
  V0 <- matrix(0, length(beta), length(beta), dimnames = list(names(beta), names(beta)))
  rk <- risk_delta(beta, V0, zfun, K)
  list(est = rk %>% select(time, risk0, risk1, logrr, rd), W = W, beta = beta, rw = rw,
       converged = f$converged)
}

# Era-specific analyses (F2-22, secondary): the same estimator fitted separately within each SIS
# eligibility era (equivalent to interacting the era with every term of the PS and hazard models).
build_eras <- function(d) {
  lapply(split(seq_len(nrow(d)), d$era), function(idx) list(idx = idx, A = build_analysis(d[idx, ])))
}
fit_all <- function(A, E, sw) {
  out <- fit_once(A, sw)$est %>% mutate(analysis = "pooled")
  for (e in names(E)) out <- bind_rows(out, fit_once(E[[e]]$A, sw[E[[e]]$idx])$est %>% mutate(analysis = e))
  out
}

# M-estimation (sandwich, clustered by PSU) risks, log RR and RD with delta-method SEs.
mest_risks <- function(A) {
  d <- A$d
  X <- model.matrix(PS_FORMULA, data = d)
  ps_glm <- suppressWarnings(glm.fit(X, d$tto, weights = d$wt_v005, family = binomial()))
  Z <- pm_design(A$pm$tto, A$pm$t)
  mm <- mest_fit(list(X = X, A = d$tto, s = d$wt_v005, alpha = ps_glm$coefficients),
                 A$pm$id, A$pm$y, Z, d$psu)
  risk_delta(mm$beta, mm$vcov_beta, zfun, K)
}

# Bootstrap strata: year x department x area; a stratum with a single PSU is merged with the
# other-area stratum of the same year and department.
boot_strata <- function(d) {
  s <- paste(d$year, d$region, d$urban, sep = "-")
  npsu <- tapply(d$psu, s, function(x) length(unique(x)))
  single <- s %in% names(npsu)[npsu == 1]
  s[single] <- paste(d$year, d$region, 1 - d$urban, sep = "-")[single]
  stopifnot(min(tapply(d$psu, s, function(x) length(unique(x)))) >= 2)
  list(strata = s, merged = sum(npsu == 1), children = sum(single))
}

# Design bootstrap (F2-16): replicate weights built as surveybootstrap::bootstrap.estimates()
# does (weights[index] * weight.scale); the estimator runs in parallel on a PSOCK cluster `cl`
# where estimate_fns.R has been sourced. With E (build_eras()), each replicate also re-fits the
# era-specific analyses on the same replicate weights. Returns replicate estimates with a column
# `analysis` ("pooled" or the era).
run_boot <- function(A, B, seed, cl, chunk = 50, label = "bootstrap", E = NULL) {
  suppressPackageStartupMessages(library(surveybootstrap))
  bs <- boot_strata(A$d)
  dd <- A$d; dd$strata_boot <- bs$strata
  parallel::clusterExport(cl, c("A", "E"), envir = environment())
  set.seed(seed)
  t0 <- Sys.time(); out <- list()
  for (start in seq(1, B, by = chunk)) {
    nb <- min(chunk, B - start + 1)
    reps <- rescaled.bootstrap.sample(survey.data = dd, survey.design = ~ psu + strata(strata_boot),
                                      num.reps = nb)
    sw_mat <- sapply(reps, function(r) {
      sw <- numeric(nrow(dd)); sw[r$index] <- dd$wt_v005[r$index] * r$weight.scale; sw
    })
    worker <- function(j, sw_mat, start) {          # uses the A exported to each worker
      o <- tryCatch(fit_all(A, E, sw_mat[, j]), error = function(e) NULL)
      if (!is.null(o)) o$rep <- start + j - 1
      o
    }
    environment(worker) <- globalenv()              # do not serialise this function's frame
    res <- parallel::parLapply(cl, seq_len(nb), worker, sw_mat = sw_mat, start = start)
    out <- c(out, res)
    message(label, ": ", start + nb - 1, "/", B, " (",
            round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), " min)")
  }
  list(boot = bind_rows(out), minutes = as.numeric(difftime(Sys.time(), t0, units = "mins")),
       strata = bs)
}

make_cluster <- function(n) {
  cl <- parallel::makeCluster(n)
  invisible(parallel::clusterEvalQ(cl, {
    source(here::here("analysis_v2", "R", "00_setup.R"))
    source(here::here("analysis_v2", "R", "mest.R"))
    source(here::here("analysis_v2", "R", "estimate_fns.R"))
  }))
  cl
}
