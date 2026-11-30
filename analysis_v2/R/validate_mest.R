# analysis_v2 — validation of the M-estimation code (F2-08), with SIMULATED outcomes only
# (no real effect is computed here).
#   (a) one row per child: mest_fit() must reproduce glm_weightit(vcov = "asympt", cluster = PSU).
#   (b) person-period data: the analytic bread matrix must match a numerical Jacobian (numDeriv).

source(here::here("analysis_v2", "R", "00_setup.R"))
source(here("analysis_v2", "R", "mest.R"))
suppressPackageStartupMessages({ library(WeightIt); library(rms) })

d <- readRDS(file.path(DATA_DIR, "sample_v2_before_cc.rds")) %>%
  filter(!is.na(tongue), !is.na(working)) %>%
  mutate(year = factor(year))
PS_FORMULA <- tto ~ rcs(age, 5) + region + urban + educ + working + tongue + rcs(wealth_rank, 5) +
  marital + year + multiple + parity_cat + male

W <- weightit(PS_FORMULA, data = d, method = "glm", estimand = "ATT", s.weights = d$wt_v005)
X <- model.matrix(PS_FORMULA, data = d)
ps_glm <- suppressWarnings(glm.fit(X, d$tto, weights = d$wt_v005, family = binomial()))
ps <- list(X = X, A = d$tto, s = d$wt_v005, alpha = ps_glm$coefficients)
stopifnot(max(abs(expit(X %*% ps$alpha) - W$ps)) < 1e-6)
w_mine <- ifelse(d$tto == 1, 1, W$ps / (1 - W$ps))
stopifnot(max(abs(w_mine - W$weights)) < 1e-8)

# (a) simulated person-level outcome, unrelated to the real outcome
set.seed(SEED)
d$ysim <- rbinom(nrow(d), 1, expit(-3 + 0.3 * d$tto + 0.5 * (d$wealth_rank - 0.5)))
gw <- glm_weightit(ysim ~ tto, data = d, family = binomial, weightit = W, vcov = "asympt",
                   cluster = ~psu)
mm <- mest_fit(ps, pp_id = seq_len(nrow(d)), y = d$ysim, Z = cbind(`(Intercept)` = 1, tto = d$tto),
               cluster = d$psu)
diff_coef <- max(abs(coef(gw) - mm$beta))
ratio_vcov <- vcov(gw) / mm$vcov_beta
cat("(a) max |coef diff| =", signif(diff_coef, 3), "\n(a) vcov(glm_weightit) / vcov(mest):\n"); print(ratio_vcov)

# (b) person-period structure on a random subsample, simulated hazards; analytic vs numerical bread
set.seed(SEED + 1)
sub <- d %>% slice_sample(n = 3000)
Xs <- model.matrix(PS_FORMULA, data = sub)
keep <- colSums(abs(Xs)) > 0 & qr(Xs)$pivot[seq_len(qr(Xs)$rank)] %in% seq_len(ncol(Xs))
Xs <- Xs[, qr(Xs)$pivot[seq_len(qr(Xs)$rank)], drop = FALSE]
fs <- suppressWarnings(glm.fit(Xs, sub$tto, weights = sub$wt_v005, family = binomial()))
ps_s <- list(X = Xs, A = sub$tto, s = sub$wt_v005, alpha = fs$coefficients)
Tn <- pmin(sub$age_m, 12)
Tn[Tn == 0] <- 1
pp <- tibble(id = rep(seq_len(nrow(sub)), Tn)) %>% group_by(id) %>% mutate(t = row_number() - 1) %>% ungroup()
pp$tto <- sub$tto[pp$id]
Zs <- with(pp, cbind(`(Intercept)` = 1, tto = tto, m0 = as.numeric(t == 0), t = t, t2 = t^2,
                     `tto:m0` = tto * (t == 0), `tto:t` = tto * t, `tto:t2` = tto * t^2))
pp$y <- rbinom(nrow(pp), 1, expit(-4 + 2 * (pp$t == 0) - 0.05 * pp$t))
ms <- mest_fit(ps_s, pp$id, pp$y, Zs, sub$psu)

stack_psi <- function(theta) {
  p <- ncol(Xs); a <- theta[1:p]; b <- theta[-(1:p)]
  e <- as.vector(expit(Xs %*% a)); w <- ifelse(sub$tto == 1, 1, e / (1 - e))
  h <- as.vector(expit(Zs %*% b)); wr <- (sub$wt_v005 * w)[pp$id]
  c(colSums(Xs * (sub$wt_v005 * (sub$tto - e))), colSums(Zs * (wr * (pp$y - h))))
}
theta <- c(ps_s$alpha, ms$beta)
J <- numDeriv::jacobian(stack_psi, theta)
# analytic bread recomputed as in mest_fit
e <- as.vector(expit(Xs %*% ps_s$alpha)); w <- ifelse(sub$tto == 1, 1, e / (1 - e))
h <- as.vector(expit(Zs %*% ms$beta)); wr <- (sub$wt_v005 * w)[pp$id]
psi_b <- rowsum(Zs * (wr * (pp$y - h)), pp$id)
A_an <- rbind(cbind(crossprod(Xs * (sub$wt_v005 * e * (1 - e)), Xs), matrix(0, ncol(Xs), ncol(Zs))),
              cbind(-crossprod(psi_b * (1 - sub$tto), Xs), crossprod(Zs * (wr * h * (1 - h)), Zs)))
rel <- max(abs(-J - A_an)) / max(abs(A_an))
cat("(b) max relative |analytic bread - numerical Jacobian| =", signif(rel, 3), "\n")
cat("(b) max |sum of estimating equations at solution| =", signif(max(abs(stack_psi(theta))), 3), "\n")

res <- tibble(check = c("(a) coefficients vs glm_weightit (max abs diff)",
                        "(a) vcov ratio glm_weightit/mest (min)", "(a) vcov ratio glm_weightit/mest (max)",
                        "(b) bread vs numDeriv (max rel diff)"),
              value = c(diff_coef, min(ratio_vcov), max(ratio_vcov), rel))
write_csv(res, file.path(RES_DIR, "validation_mest.csv"))
print(res)
