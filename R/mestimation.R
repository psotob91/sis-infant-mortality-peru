# M-estimation (stacked estimating equations) for a pooled logistic discrete-time hazard model
# with inverse probability weights, fitted to person-month data.
#
# WeightIt::glm_weightit() requires one outcome row per row of the weightit object (one per child);
# person-month data have one row per child and month. These functions program the same estimator:
# logistic propensity score with survey weights, ATT weights, weighted pooled logistic hazard model,
# and a sandwich variance that accounts for the estimation of the propensity score, clustered by PSU.
# validate_mestimation() checks them against glm_weightit() and against numerical derivatives.
#
# Notation (person i, person-month row r):
#   PS:      psi_a,i = s_i X_i (A_i - e_i),  e_i = expit(X_i alpha)
#   weights: w_i = A_i + (1 - A_i) e_i / (1 - e_i)           (ATT; dw/dalpha = (1-A_i) w_i X_i)
#   outcome: psi_b,i = sum_{r in i} s_i w_i Z_r (y_r - h_r),  h_r = expit(Z_r beta)
#   V = A^-1 B A^-T, A = -sum d psi / d theta', B = sum_clusters (sum_i psi_i)(sum_i psi_i)'

expit <- function(x) 1 / (1 + exp(-x))

# ps_fit: list(X = n x p model matrix, A = 0/1, s = sampling weights, alpha = coefficients)
# pp_id: index of the person of each person-month row; y: 0/1; Z: model matrix of the hazard model
# cluster: vector of length n
mest_fit <- function(ps_fit, pp_id, y, Z, cluster, beta_start = NULL) {
  X <- ps_fit$X; A <- ps_fit$A; s <- ps_fit$s; alpha <- ps_fit$alpha
  n <- nrow(X); p <- ncol(X); q <- ncol(Z)
  e <- as.vector(expit(X %*% alpha))
  w <- ifelse(A == 1, 1, e / (1 - e))
  wr <- (s * w)[pp_id]

  fit <- suppressWarnings(glm.fit(Z, y, weights = wr, family = binomial(), start = beta_start,
                                  control = glm.control(epsilon = 1e-12, maxit = 100)))
  if (!fit$converged) stop("Hazard model did not converge")
  beta <- fit$coefficients
  h <- as.vector(expit(Z %*% beta))

  # person-level scores (persons without person-months contribute 0 to the hazard model)
  psi_a <- X * (s * (A - e))
  psi_b_obs <- rowsum(Z * (wr * (y - h)), pp_id, reorder = TRUE)
  psi_b <- matrix(0, n, q, dimnames = list(NULL, colnames(Z)))
  psi_b[as.integer(rownames(psi_b_obs)), ] <- psi_b_obs
  psi <- cbind(psi_a, psi_b)

  # bread
  Aaa <- crossprod(X * (s * e * (1 - e)), X)
  Abb <- crossprod(Z * (wr * h * (1 - h)), Z)
  Aba <- -crossprod(psi_b * (1 - A), X)
  Abr <- rbind(cbind(Aaa, matrix(0, p, q)), cbind(Aba, Abb))

  # meat, clustered, with the finite-cluster correction of glm_weightit()
  U <- rowsum(psi, cluster)
  G <- nrow(U)
  B <- crossprod(U) * G / (G - 1)
  Ainv <- solve(Abr)
  V <- Ainv %*% B %*% t(Ainv)
  nm <- c(paste0("ps:", colnames(X)), colnames(Z))
  dimnames(V) <- list(nm, nm)
  list(beta = beta, vcov_beta = V[p + seq_len(q), p + seq_len(q), drop = FALSE], vcov = V,
       bread = Abr, n = n, n_rows = length(y), n_clusters = G, converged = fit$converged)
}

# Cumulative risks, RR and RD at months 1..K with delta-method standard errors.
# zfun(arm, t) returns the design row of the hazard model (named like beta) for arm and month t.
risk_delta <- function(beta, V, zfun, K = 12) {
  g <- function(arm, m) {
    Zm <- t(sapply(0:(m - 1), function(t) zfun(arm, t)))
    if (m == 1) Zm <- matrix(Zm, nrow = 1, dimnames = list(NULL, names(zfun(arm, 0))))
    Zm <- Zm[, names(beta), drop = FALSE]
    h <- as.vector(expit(Zm %*% beta))
    S <- prod(1 - h)
    list(risk = 1 - S, grad = S * colSums(Zm * h))
  }
  out <- vector("list", K)
  for (m in 1:K) {
    r0 <- g(0, m); r1 <- g(1, m)
    se <- function(gr) sqrt(as.numeric(t(gr) %*% V %*% gr))
    out[[m]] <- tibble::tibble(
      time = m, risk0 = r0$risk, se_risk0 = se(r0$grad), risk1 = r1$risk, se_risk1 = se(r1$grad),
      logrr = log(r1$risk / r0$risk), se_logrr = se(r1$grad / r1$risk - r0$grad / r0$risk),
      rd = r1$risk - r0$risk, se_rd = se(r1$grad - r0$grad))
  }
  dplyr::bind_rows(out)
}

# Validation with SIMULATED outcomes (the recorded deaths are not used).
#   (a) one row per child: mest_fit() must reproduce glm_weightit(vcov = "asympt", cluster = PSU)
#   (b) person-month data: the analytic bread matrix must match a numerical Jacobian
validate_mestimation <- function(d, seed = SEED, n_sub = 3000) {
  W <- weightit(PS_FORMULA, data = d, method = "glm", estimand = "ATT", s.weights = d$wt_v005)
  X <- model.matrix(PS_FORMULA, data = d)
  ps_glm <- suppressWarnings(glm.fit(X, d$tto, weights = d$wt_v005, family = binomial()))
  ps <- list(X = X, A = d$tto, s = d$wt_v005, alpha = ps_glm$coefficients)
  stopifnot(max(abs(expit(X %*% ps$alpha) - W$ps)) < 1e-6)
  w_own <- ifelse(d$tto == 1, 1, W$ps / (1 - W$ps))
  stopifnot(max(abs(w_own - W$weights)) < 1e-8)

  # (a)
  set.seed(seed)
  d$ysim <- rbinom(nrow(d), 1, expit(-3 + 0.3 * d$tto + 0.5 * (d$wealth_rank - 0.5)))
  gw <- glm_weightit(ysim ~ tto, data = d, family = binomial, weightit = W, vcov = "asympt",
                     cluster = ~psu)
  mm <- mest_fit(ps, pp_id = seq_len(nrow(d)), y = d$ysim, Z = cbind(`(Intercept)` = 1, tto = d$tto),
                 cluster = d$psu)
  diff_coef <- max(abs(coef(gw) - mm$beta))
  ratio_vcov <- vcov(gw) / mm$vcov_beta

  # (b) random subsample, simulated hazards
  set.seed(seed + 1)
  sub <- d %>% slice_sample(n = min(n_sub, nrow(d)))
  Xs <- model.matrix(PS_FORMULA, data = sub)
  Xs <- Xs[, qr(Xs)$pivot[seq_len(qr(Xs)$rank)], drop = FALSE]
  fs <- suppressWarnings(glm.fit(Xs, sub$tto, weights = sub$wt_v005, family = binomial()))
  ps_s <- list(X = Xs, A = sub$tto, s = sub$wt_v005, alpha = fs$coefficients)
  Tn <- pmin(sub$age_m, 12)
  Tn[Tn == 0] <- 1
  pp <- tibble(id = rep(seq_len(nrow(sub)), Tn)) %>% group_by(id) %>% mutate(t = row_number() - 1) %>% ungroup()
  pp$tto <- sub$tto[pp$id]
  Zs <- pm_design(pp$tto, pp$t)
  pp$y <- rbinom(nrow(pp), 1, expit(-4 + 2 * (pp$t == 0) - 0.05 * pp$t))
  ms <- mest_fit(ps_s, pp$id, pp$y, Zs, sub$psu)
  stack_psi <- function(theta) {
    p <- ncol(Xs); a <- theta[1:p]; b <- theta[-(1:p)]
    e <- as.vector(expit(Xs %*% a)); w <- ifelse(sub$tto == 1, 1, e / (1 - e))
    h <- as.vector(expit(Zs %*% b)); wr <- (sub$wt_v005 * w)[pp$id]
    c(colSums(Xs * (sub$wt_v005 * (sub$tto - e))), colSums(Zs * (wr * (pp$y - h))))
  }
  J <- numDeriv::jacobian(stack_psi, c(ps_s$alpha, ms$beta))
  rel <- max(abs(-J - ms$bread)) / max(abs(ms$bread))
  tibble(check = c("(a) coefficients vs glm_weightit (max abs diff)",
                   "(a) vcov ratio glm_weightit/mest (min)", "(a) vcov ratio glm_weightit/mest (max)",
                   "(b) bread vs numDeriv (max rel diff)"),
         value = c(diff_coef, min(ratio_vcov), max(ratio_vcov), rel))
}
