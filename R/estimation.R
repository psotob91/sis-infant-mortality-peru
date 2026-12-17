# Estimator: propensity score weighting (ATT) and weighted discrete-time hazard model.
#
#   person-months   a death at b7 = k <= 11 is an event in month k; follow-up is censored at 12
#                   months; a living child of a completed months contributes months 0..min(a,12)-1
#   hazard model    logit h(t) = tto x [1{t = 0} + t + t^2], t = 0..11
#   weights         survey weight (V005/1e6) x ATT weight; the survey weight also enters the
#                   propensity score model as a sampling weight

pm_design <- function(tto, t) {
  cbind(`(Intercept)` = 1, tto = tto, m0 = as.numeric(t == 0), t = t, t2 = t^2,
        `tto:m0` = tto * (t == 0), `tto:t` = tto * t, `tto:t2` = tto * t^2)
}
zfun <- function(arm, t) pm_design(arm, t)[1, ]

# Person-month structure of a data set with one row per child.
build_analysis <- function(d) {
  d$id <- seq_len(nrow(d))
  n_months <- with(d, case_when(dead == 1 & age_death_m <= 11 ~ age_death_m + 1,
                                dead == 1 ~ 12, TRUE ~ pmin(age_m, 12)))
  event_month <- with(d, if_else(dead == 1 & age_death_m <= 11, age_death_m, NA_real_))
  id <- rep(d$id, n_months)
  t <- sequence(n_months) - 1L
  y <- as.integer(!is.na(event_month[id]) & t == event_month[id])
  tto <- d$tto[id]
  list(d = d, pm = tibble(id = id, t = t, y = y, tto = tto), cell = tto * K + t + 1, n_months = n_months)
}

# Analysis object of the children of the rounds `years` of d (round and department as factors of the
# subset; `rows` = their position in d).
subset_analysis <- function(d, years = YEARS) {
  rows <- which(d$year %in% years)
  A <- build_analysis(d[rows, ] %>% mutate(year = factor(year), region = factor(region)))
  A$rows <- rows
  A
}
# The four sets of rounds for one age window.
subset_analyses <- function(analytic, w) {
  d <- analytic %>% filter(window <= w)
  lapply(SUBSETS, function(years) subset_analysis(d, years))
}

# Weighted pooled logistic model fitted to the 24 arm x month cells (sufficient statistics: the
# estimates are those of the person-month fit; see check_aggregation()).
fit_hazard <- function(A, rw) {
  cells <- pm_design(rep(0:1, each = K), rep(0:(K - 1), 2))
  wt <- rowsum(rw, A$cell, reorder = TRUE)[, 1]
  ev <- rowsum(rw * A$pm$y, A$cell, reorder = TRUE)[, 1]
  idx <- as.integer(names(wt))
  suppressWarnings(glm.fit(cells[idx, , drop = FALSE], ev / wt, weights = wt, family = binomial(),
                           control = glm.control(epsilon = 1e-12, maxit = 100)))
}
no_variance <- function(b) matrix(0, length(b), length(b), dimnames = list(names(b), names(b)))

# One fit with sampling weights sw (the survey weights or the weights of a bootstrap replicate).
fit_once <- function(A, sw) {
  dd <- A$d; dd$sw <- sw
  keep <- sw > 0
  W <- weightit(PS_FORMULA, data = dd[keep, ], method = "glm", estimand = "ATT", s.weights = "sw")
  w <- numeric(nrow(dd)); w[keep] <- W$weights
  W$env <- NULL; attr(W, "Mparts") <- NULL       # copies of the calling environment (> 1 GB), not used
  rw <- (sw * w)[A$pm$id]
  f <- fit_hazard(A, rw)
  rk <- risk_delta(f$coefficients, no_variance(f$coefficients), zfun, K)
  list(est = rk %>% select(time, risk0, risk1, logrr, rd), W = W, beta = f$coefficients, rw = rw,
       converged = f$converged)
}

# M-estimation (sandwich variance clustered by PSU) of the risks, log RR and RD.
mest_risks <- function(A) {
  d <- A$d
  X <- model.matrix(PS_FORMULA, data = d)
  ps_glm <- suppressWarnings(glm.fit(X, d$tto, weights = d$wt_v005, family = binomial()))
  mm <- mest_fit(list(X = X, A = d$tto, s = d$wt_v005, alpha = ps_glm$coefficients),
                 A$pm$id, A$pm$y, pm_design(A$pm$tto, A$pm$t), d$psu)
  risk_delta(mm$beta, mm$vcov_beta, zfun, K)
}

# Point estimates, sandwich limits and description of one set of rounds and age window.
estimate_set <- function(A, subset, window) {
  d <- A$d
  point <- fit_once(A, d$wt_v005)
  stopifnot(point$converged)
  w0 <- (d$wt_v005 * point$W$weights)[d$tto == 0]
  neo <- d$dead == 1 & d$age_death_m == 0; d12 <- d$dead == 1 & d$age_death_m <= 11
  obs1 <- d$dead == 1 | d$age_m >= 1                         # first month of life observed
  risk_design <- function(g) weighted.mean(neo[obs1 & d$tto == g], d$wt_v005[obs1 & d$tto == g])
  wd0 <- (d$wt_v005 * point$W$weights)[neo & d$tto == 0]
  info <- tibble(subset = subset, window = window, n0 = sum(d$tto == 0), n1 = sum(d$tto == 1),
                 neonatal_deaths0 = sum(neo & d$tto == 0), neonatal_deaths1 = sum(neo & d$tto == 1),
                 deaths12_0 = sum(d12 & d$tto == 0), deaths12_1 = sum(d12 & d$tto == 1),
                 person_months = nrow(A$pm), children_no_rows = sum(A$n_months == 0),
                 pct_treated_design = 100 * weighted.mean(d$tto, d$wt_v005),
                 neonatal_risk0_design = risk_design(0), neonatal_risk1_design = risk_design(1),
                 max_att_weight0 = max(point$W$weights[d$tto == 0]),
                 ess0 = sum(w0)^2 / sum(w0^2), ess0_pct = 100 * sum(w0)^2 / sum(w0^2) / sum(d$tto == 0),
                 top_death_share0 = if (length(wd0)) max(wd0) / sum(wd0) else NA_real_)
  z <- qnorm(0.975)
  est <- point$est %>% mutate(rr = exp(logrr)) %>%
    left_join(mest_risks(A) %>%
                transmute(time, se_logrr_mest = se_logrr, se_rd_mest = se_rd,
                          rr_lo_mest = exp(logrr - z * se_logrr), rr_hi_mest = exp(logrr + z * se_logrr),
                          rd_lo_mest = rd - z * se_rd, rd_hi_mest = rd + z * se_rd), by = "time") %>%
    mutate(subset = subset, window = window, .before = 1)
  list(point = point, est = est, info = info)
}
estimate_window <- function(sets, window, engine) imap(sets, ~ estimate_set(.x, .y, window))

# The 24-cell fit equals the person-month fit.
check_aggregation <- function(A, point) {
  full <- suppressWarnings(glm.fit(pm_design(A$pm$tto, A$pm$t), A$pm$y, weights = point$rw,
                                   family = binomial(), control = glm.control(epsilon = 1e-12, maxit = 100)))
  v <- max(abs(full$coefficients - point$beta)); stopifnot(v < 1e-6)
  tibble(check = "hazard model: 24-cell aggregated vs person-month fit (max abs coef diff)", value = v)
}

# Weighted life table without a functional form (check of the hazard model).
life_table_weighted <- function(A, rw) {
  A$pm %>% mutate(w = rw) %>% group_by(tto, t) %>%
    summarise(h = sum(w * y) / sum(w), .groups = "drop") %>% group_by(tto) %>% arrange(t) %>%
    mutate(risk = 1 - cumprod(1 - h), time = t + 1) %>% ungroup() %>%
    select(tto, time, risk) %>% pivot_wider(names_from = tto, values_from = risk, names_prefix = "km_risk")
}
events_by_month <- function(A) {
  A$pm %>% group_by(tto, t) %>% summarise(at_risk = n(), deaths = sum(y), .groups = "drop")
}
