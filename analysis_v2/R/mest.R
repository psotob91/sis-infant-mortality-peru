# analysis_v2 — M-estimation (stacked estimating equations) for an IPW pooled logistic
# discrete-time hazard model fitted to person-period data (F2-01, implementation F2-08).
#
# Why not glm_weightit(): WeightIt 2.1.0 requires the outcome data to have exactly the rows of
# the weightit object (one row per child); person-period data have one row per child-month.
# This file programs the same estimator: propensity-score logistic model with survey weights,
# ATT weights, weighted pooled logistic hazard model, and a sandwich variance that accounts for
# the estimation of the propensity score, clustered by PSU (strata ignored, as in glm_weightit).
# validate_mest() checks it against glm_weightit() where both apply (one row per child).
#
# Notation (person i, person-period row r):
#   PS:      psi_a,i = s_i X_i (A_i - e_i),  e_i = expit(X_i alpha)
#   weights: w_i = A_i + (1 - A_i) e_i / (1 - e_i)           (ATT; dw/dalpha = (1-A_i) w_i X_i)
#   outcome: psi_b,i = sum_{r in i} s_i w_i Z_r (y_r - h_r),  h_r = expit(Z_r beta)
#   V = A^-1 B A^-T, A = -sum d psi / d theta', B = sum_clusters (sum_i psi_i)(sum_i psi_i)'

expit <- function(x) 1 / (1 + exp(-x))

# ps_fit: list(X = n x p model matrix, A = 0/1, s = sampling weights, alpha = coefficients)
# pp: person-period data with columns id (1..n, index into the person-level data), y (0/1)
# Z: person-period model matrix for the hazard model
# cluster: vector of length n (person level)
mest_fit <- function(ps_fit, pp_id, y, Z, cluster, beta_start = NULL) {
  X <- ps_fit$X; A <- ps_fit$A; s <- ps_fit$s; alpha <- ps_fit$alpha
  n <- nrow(X); p <- ncol(X); q <- ncol(Z)
  e <- as.vector(expit(X %*% alpha))
  w <- ifelse(A == 1, 1, e / (1 - e))
  wr <- (s * w)[pp_id]                                  # row weights s_i w_i

  fit <- suppressWarnings(glm.fit(Z, y, weights = wr, family = binomial(), start = beta_start,
                                  control = glm.control(epsilon = 1e-12, maxit = 100)))
  if (!fit$converged) stop("Hazard model did not converge")
  beta <- fit$coefficients
  h <- as.vector(expit(Z %*% beta))

  # person-level scores
  psi_a <- X * (s * (A - e))                                       # n x p
  psi_b_obs <- rowsum(Z * (wr * (y - h)), pp_id, reorder = TRUE)   # persons with >= 1 row
  psi_b <- matrix(0, n, q, dimnames = list(NULL, colnames(Z)))      # persons with 0 rows: 0
  psi_b[as.integer(rownames(psi_b_obs)), ] <- psi_b_obs
  psi <- cbind(psi_a, psi_b)

  # bread
  Aaa <- crossprod(X * (s * e * (1 - e)), X)
  Abb <- crossprod(Z * (wr * h * (1 - h)), Z)
  Aba <- -crossprod(psi_b * (1 - A), X)                            # q x p
  Abr <- rbind(cbind(Aaa, matrix(0, p, q)), cbind(Aba, Abb))

  # meat (clustered)
  U <- rowsum(psi, cluster)
  G <- nrow(U)
  B <- crossprod(U) * G / (G - 1)          # finite-cluster correction, as in glm_weightit()
  Ainv <- solve(Abr)
  V <- Ainv %*% B %*% t(Ainv)
  nm <- c(paste0("ps:", colnames(X)), colnames(Z))
  dimnames(V) <- list(nm, nm)
  list(beta = beta, vcov_beta = V[p + seq_len(q), p + seq_len(q), drop = FALSE], vcov = V,
       n = n, n_rows = length(y), n_clusters = nrow(U), converged = fit$converged)
}

# Cumulative risks, RR and RD at months 1..K with delta-method SEs.
# zfun(arm, t) must return the hazard-model design row (named like colnames of Z) for arm/time t.
risk_delta <- function(beta, V, zfun, K = 12) {
  out <- vector("list", K)
  g <- function(arm, m) {
    Zm <- t(sapply(0:(m - 1), function(t) zfun(arm, t)))
    if (m == 1) Zm <- matrix(Zm, nrow = 1, dimnames = list(NULL, names(zfun(arm, 0))))
    Zm <- Zm[, names(beta), drop = FALSE]
    h <- as.vector(expit(Zm %*% beta))
    S <- prod(1 - h)
    list(risk = 1 - S, grad = S * colSums(Zm * h))       # d risk / d beta
  }
  for (m in 1:K) {
    r0 <- g(0, m); r1 <- g(1, m)
    se <- function(gr) sqrt(as.numeric(t(gr) %*% V %*% gr))
    g_logrr <- r1$grad / r1$risk - r0$grad / r0$risk
    g_rd <- r1$grad - r0$grad
    out[[m]] <- tibble::tibble(
      time = m, risk0 = r0$risk, se_risk0 = se(r0$grad), risk1 = r1$risk, se_risk1 = se(r1$grad),
      logrr = log(r1$risk / r0$risk), se_logrr = se(g_logrr), rd = r1$risk - r0$risk, se_rd = se(g_rd))
  }
  dplyr::bind_rows(out)
}

# Rubin's rules for a scalar estimate across m imputations (Barnard-Rubin df).
rubin <- function(est, se, df_com = Inf) {
  m <- length(est); qbar <- mean(est); W <- mean(se^2); B <- var(est); Tv <- W + (1 + 1 / m) * B
  lambda <- (1 + 1 / m) * B / Tv
  df_old <- (m - 1) / lambda^2
  df_obs <- if (is.finite(df_com)) (df_com + 1) / (df_com + 3) * df_com * (1 - lambda) else Inf
  df <- if (is.finite(df_obs)) 1 / (1 / df_old + 1 / df_obs) else df_old
  c(est = qbar, se = sqrt(Tv), df = df, fmi = lambda)
}
