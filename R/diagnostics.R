# Diagnostics and sensitivity analyses without bootstrap (counts, point estimates and sandwich
# standard errors) of the primary sample: last live births aged 12 months or less.

neonatal_death <- function(d) d$dead == 1 & d$age_death_m == 0
first_month_observed <- function(d) d$dead == 1 | d$age_m >= 1
eff_size <- function(w) sum(w)^2 / sum(w^2)
pick <- function(e, label) e %>% filter(time %in% c(1, 12)) %>% mutate(analysis = label, .before = 1)

# Risks, RR and RD from person weights w (survey x ATT) and optional person-month weights.
estimate_with_weights <- function(A, w, pmw = 1) {
  f <- fit_hazard(A, w[A$pm$id] * pmw)
  risk_delta(f$coefficients, no_variance(f$coefficients), zfun, K) %>%
    select(time, risk0, risk1, logrr, rd) %>% mutate(rr = exp(logrr))
}

# Children, deaths and neonatal risk by survey round and group.
describe_rounds <- function(d12) {
  d12 %>% mutate(neo = neonatal_death(d12), d12m = dead == 1 & age_death_m <= 11, o1 = first_month_observed(d12)) %>%
    group_by(year, tto) %>%
    summarise(n = n(), neonatal_deaths = sum(neo), deaths_12m = sum(d12m),
              neonatal_risk_crude = 1000 * sum(neo) / sum(o1),
              neonatal_risk_design = 1000 * weighted.mean(neo[o1], wt_v005[o1]),
              pct_of_round_design = sum(wt_v005)) %>%
    group_by(year) %>% mutate(pct_of_round_design = 100 * pct_of_round_design / sum(pct_of_round_design)) %>%
    ungroup()
}

# Crude, design-weighted and ATT-weighted risks, by set of rounds and group. The unadjusted risk by 12
# months is that of a life table (hazards by month) with person weights w.
unadjusted_risks <- function(sets, fits) {
  lt12 <- function(A, w, g) {
    p <- A$pm[A$pm$tto == g, ]; v <- w[p$id]
    1000 * (1 - prod(1 - tapply(v * p$y, p$t, sum) / tapply(v, p$t, sum)))
  }
  map_dfr(names(sets), function(nm) {
    A <- sets[[nm]]; d <- A$d; est <- fits[[nm]]$point$est
    nn <- neonatal_death(d); o1 <- first_month_observed(d)
    map_dfr(0:1, function(g) {
      i <- d$tto == g
      tibble(subset = nm, tto = g, n = sum(i), neonatal_deaths = sum(nn & i),
             neonatal_risk_crude = 1000 * sum(nn & i) / sum(o1 & i),
             neonatal_risk_design = 1000 * weighted.mean(nn[o1 & i], d$wt_v005[o1 & i]),
             neonatal_risk_att = 1000 * est[[paste0("risk", g)]][1],
             risk12_crude = lt12(A, rep(1, nrow(d)), g), risk12_design = lt12(A, d$wt_v005, g),
             risk12_att = 1000 * est[[paste0("risk", g)]][12])
    })
  })
}

# Influence of the neonatal deaths of the comparison group with the largest weights.
influence_of_deaths <- function(sets, fits) {
  map_dfr(names(sets), function(nm) {
    d <- sets[[nm]]$d; point <- fits[[nm]]$point
    ws <- d$wt_v005 * point$W$weights
    dth <- which(neonatal_death(d) & d$tto == 0); ord <- dth[order(-ws[dth])]
    without <- function(k) {
      Ak <- subset_analysis(d[-ord[seq_len(k)], ] %>% mutate(year = as.integer(as.character(year))), SUBSETS[[nm]])
      pick(fit_once(Ak, Ak$d$wt_v005)$est %>% mutate(rr = exp(logrr)),
           paste0("without the ", k, " heaviest comparison neonatal death(s)"))
    }
    bind_rows(pick(point$est %>% mutate(rr = exp(logrr)), "all children"), without(1), without(2)) %>%
      mutate(subset = nm, .before = 1) %>%
      mutate(share_heaviest_death = ws[ord[1]] / sum(ws[dth]),
             share_two_heaviest = sum(ws[ord[1:2]]) / sum(ws[dth]),
             round_heaviest = as.character(d$year[ord[1]]), round_second = as.character(d$year[ord[2]]))
  })
}

# Month of the interview. Age is a difference of century-month codes (a = v008 - b3). In the main rule
# a living child contributes months 0..a-1 and a dead child months 0..k, with the death in month k
# (k may equal a). Alternatives:
#   half      a living child also contributes half a month in interval a (a <= 11)
#   complete  follow-up stops at interval a-1 for everybody; a death in interval a is not counted
person_months_rule <- function(d, rule) {
  a <- pmin(d$age_m, 12); k <- d$age_death_m
  died <- d$dead == 1 & k <= 11
  if (rule == "complete") died <- died & k <= d$age_m - 1
  n_full <- ifelse(died, k + 1, ifelse(d$dead == 1 & rule != "complete", 12, a))
  extra <- rule == "half" & d$dead == 0 & d$age_m <= 11
  n_rows <- n_full + extra
  id <- rep(seq_len(nrow(d)), n_rows); t <- sequence(n_rows) - 1L
  y <- as.integer(died[id] & t == k[id])
  pmw <- ifelse(extra[id] & t == d$age_m[id], 0.5, 1)
  list(d = d, pm = tibble(id = id, t = t, y = y, tto = d$tto[id]), cell = d$tto[id] * K + t + 1, pmw = pmw)
}
sensitivity_interview_month <- function(A, point) {
  d <- A$d; w <- d$wt_v005 * point$W$weights
  rules <- c("main rule" = "base", "half month for survivors in the interview interval" = "half",
             "follow-up ends at the last complete interval" = "complete")
  out <- map_dfr(rules, function(r) {
    P <- person_months_rule(d, r)
    pick(estimate_with_weights(P, w, P$pmw), r) %>%
      mutate(person_months = sum(P$pmw), deaths0 = sum(P$pm$y[P$pm$tto == 0]), deaths1 = sum(P$pm$y[P$pm$tto == 1]),
             neonatal_deaths0 = sum(P$pm$y[P$pm$tto == 0 & P$pm$t == 0]),
             neonatal_deaths1 = sum(P$pm$y[P$pm$tto == 1 & P$pm$t == 0]))
  }, .id = "rule")
  stopifnot(max(abs(out$logrr[out$analysis == "base"] - point$est$logrr[c(1, 12)])) < 1e-8)
  out
}

# Truncation of the ATT weights of the comparison group.
sensitivity_truncation <- function(A, point) {
  d <- A$d; w_att <- point$W$weights; c0 <- d$tto == 0
  truncated <- function(p) {
    cut <- quantile(w_att[c0], p); wt <- w_att; wt[c0] <- pmin(wt[c0], cut)
    pick(estimate_with_weights(A, d$wt_v005 * wt),
         paste0("ATT weights of the comparison group truncated at percentile ", 100 * p)) %>%
      mutate(cutoff = cut, n_truncated = sum(w_att[c0] > cut))
  }
  bind_rows(pick(point$est %>% mutate(rr = exp(logrr)), "no truncation") %>%
              mutate(cutoff = max(w_att[c0]), n_truncated = 0), truncated(0.99), truncated(0.95))
}

# Distribution of the weights, effective sample size and overlap of the propensity scores.
describe_weights <- function(A, point) {
  d <- A$d; w_att <- point$W$weights; ps <- point$W$ps; w <- d$wt_v005 * w_att; c0 <- d$tto == 0
  tibble(n_comparison = sum(c0), n_treated = sum(!c0),
         ess_comparison_survey_weights = eff_size(d$wt_v005[c0]), ess_comparison_att_weights = eff_size(w_att[c0]),
         ess_comparison_survey_x_att = eff_size(w[c0]), ess_treated_survey_weights = eff_size(d$wt_v005[!c0]),
         max_att_weight = max(w_att[c0]), p99_att_weight = quantile(w_att[c0], 0.99), median_att_weight = median(w_att[c0]),
         ps_min_comparison = min(ps[c0]), ps_max_comparison = max(ps[c0]), ps_min_treated = min(ps[!c0]), ps_max_treated = max(ps[!c0]),
         treated_above_max_comparison_ps = sum(ps[!c0] > max(ps[c0])), comparison_below_min_treated_ps = sum(ps[c0] < min(ps[!c0])),
         treated_ps_above_0.99 = sum(ps[!c0] > 0.99), comparison_ps_above_0.99 = sum(ps[c0] > 0.99))
}

# E-values of the estimate and of the limit closest to the null (1 when the interval includes it).
evalue <- function(rr) { r <- ifelse(rr < 1, 1 / rr, rr); r + sqrt(r * (r - 1)) }
evalue_table <- function(effects) {
  effects %>% filter(window == 12, time %in% c(1, 12)) %>%
    transmute(subset, time, rr, rr_bc_lo, rr_bc_hi, evalue_point = evalue(rr),
              evalue_limit = case_when(rr_bc_lo <= 1 & rr_bc_hi >= 1 ~ 1,
                                       rr < 1 ~ evalue(rr_bc_hi), TRUE ~ evalue(rr_bc_lo)))
}

# Clusters repeated between rounds. INEI draws each round from a master sample that covers several
# years and keeps part of its clusters as a panel (different dwellings) in the following round. Master
# samples according to the technical notes: 2009-2011, 2012-2014, 2015-2017, 2018-2020, 2021-2024. A
# code repeated within a master sample is treated here as one cluster; the primary analysis treats it
# as one cluster per round. A repeated code does not prove that the cluster is the same, so this is an
# upper bound of the linkage.
sensitivity_clusters <- function(A) {
  yr <- as.integer(as.character(A$d$year))
  block <- case_when(yr <= 2011 ~ "2009-2011", yr <= 2014 ~ "2012-2014", yr <= 2017 ~ "2015-2017",
                     yr <= 2020 ~ "2018-2020", TRUE ~ "2021-2024")
  linked <- A; linked$d$psu <- paste0(block, "-", A$d$v021)
  b <- mest_risks(A); l <- mest_risks(linked); i <- c(1, 12)
  tibble(time = i, clusters_by_round = n_distinct(A$d$psu), clusters_linked = n_distinct(linked$d$psu),
         se_logrr_by_round = b$se_logrr[i], se_logrr_linked = l$se_logrr[i],
         se_rd_by_round = b$se_rd[i], se_rd_linked = l$se_rd[i]) %>%
    mutate(ratio_se_logrr = se_logrr_linked / se_logrr_by_round, ratio_se_rd = se_rd_linked / se_rd_by_round)
}

# SIS during pregnancy by insurance at the interview.
exposure_by_insurance <- function(d12) {
  d12 %>% group_by(regime, tto, tto_interview) %>%
    summarise(n = n(), w = sum(wt_v005), neonatal_deaths = sum(dead == 1 & age_death_m == 0)) %>%
    group_by(regime, tto) %>% mutate(pct_design_within_exposure = 100 * w / sum(w)) %>% ungroup() %>% select(-w)
}
# The same children with insurance at the interview as the exposure.
sensitivity_exposure <- function(d12) {
  z <- qnorm(0.975)
  map_dfr(SUBSETS, function(y) {
    A <- subset_analysis(d12 %>% mutate(tto = tto_interview), y)
    pick(fit_once(A, A$d$wt_v005)$est %>% mutate(rr = exp(logrr)), "exposure = insurance at the interview") %>%
      left_join(mest_risks(A) %>% transmute(time, rr_lo_mest = exp(logrr - z * se_logrr),
                                            rr_hi_mest = exp(logrr + z * se_logrr)), by = "time") %>%
      mutate(n0 = sum(A$d$tto == 0), n1 = sum(A$d$tto == 1),
             neonatal_deaths0 = sum(neonatal_death(A$d) & A$d$tto == 0),
             neonatal_deaths1 = sum(neonatal_death(A$d) & A$d$tto == 1))
  }, .id = "subset")
}

# Dates of interview and birth (century-month codes).
describe_dates <- function(d12) {
  cmc <- function(x) sprintf("%d-%02d", 1900 + (x - 1) %/% 12, (x - 1) %% 12 + 1)
  dates <- function(x) x %>% summarise(first_interview = cmc(min(v008)), last_interview = cmc(max(v008)),
                                       first_birth = cmc(min(b3)), last_birth = cmc(max(b3)))
  bind_rows(d12 %>% mutate(year = as.character(year)) %>% group_by(year) %>% dates(),
            d12 %>% dates() %>% mutate(year = "Total", .before = 1))
}
# Last births of 2015-2016 conceived (month of birth minus 9) before, or born by, November 2014, when
# the direct enrolment of pregnant women came into force (DS 305-2014-EF); unweighted percentages.
births_before_enrolment <- function(d12) {
  nov14 <- (2014 - 1900) * 12 + 11
  d12 %>% filter(year %in% 2015:2016) %>% group_by(year) %>%
    summarise(n = n(), pct_conceived = 100 * mean(b3 - 9 < nov14), pct_born = 100 * mean(b3 <= nov14))
}

# Antenatal care and duration of the pregnancy by exposure group (descriptive).
#   M13    months of pregnancy at the first antenatal visit (REC41)
#   M14    number of antenatal visits (REC41; 0 = none)
#   Q220A  duration of the pregnancy in completed months, 5-9 (REC21; rounds 2018-2024)
describe_pregnancy <- function(d12) {
  d <- d12 %>% mutate(
    first_visit = case_when(m14 == 0 ~ "No antenatal visit", m13 %in% 0:3 ~ "Months 0–3", m13 %in% 4:6 ~ "Months 4–6",
                            m13 %in% 7:9 ~ "Months 7–9", TRUE ~ "Not known"),
    visits = case_when(m14 == 0 ~ "None", m14 %in% 1:5 ~ "1–5", m14 %in% 6:90 ~ "6 or more", TRUE ~ "Not known"),
    duration = case_when(year < 2018 ~ NA_character_, q220a %in% 5:7 ~ "5–7 months", q220a == 8 ~ "8 months",
                         q220a == 9 ~ "9 months", TRUE ~ "Not known"))
  lev <- list(first_visit = c("No antenatal visit", "Months 0–3", "Months 4–6", "Months 7–9", "Not known"),
              visits = c("None", "1–5", "6 or more", "Not known"),
              duration = c("5–7 months", "8 months", "9 months", "Not known"))
  map_dfr(names(lev), function(v) {
    d %>% filter(!is.na(.data[[v]])) %>%
      group_by(tto, level = .data[[v]]) %>% summarise(n = n(), w = sum(wt_v005), .groups = "drop") %>%
      complete(tto, level = lev[[v]], fill = list(n = 0L, w = 0)) %>%
      group_by(tto) %>% mutate(n_group = sum(n), pct_weighted = 100 * w / sum(w)) %>% ungroup() %>%
      mutate(variable = v, rounds = if (v == "duration") "2018-2024" else "2010-2024", level = factor(level, lev[[v]])) %>%
      arrange(level, tto) %>% transmute(variable, rounds, level = as.character(level), tto, n, n_group, pct_weighted)
  })
}

# Covariate balance (standardized mean differences and Kolmogorov-Smirnov statistics).
balance_table <- function(W) {
  b <- cobalt::bal.tab(W, stats = c("mean.diffs", "ks.statistics"), binary = "std", un = TRUE)$Balance
  b <- b[rownames(b) != "prop.score", ]
  tibble(term = rownames(b), type = b$Type, smd_un = b$Diff.Un, smd_w = b$Diff.Adj, ks_un = b$KS.Un, ks_w = b$KS.Adj)
}
positivity_balance <- function(sets, fits) {
  map_dfr(names(sets), function(nm) {
    d <- sets[[nm]]$d; W <- fits[[nm]]$point$W; b <- balance_table(W); t1 <- d$tto == 1
    tibble(subset = nm, window = 12, n0 = sum(!t1), n1 = sum(t1), max_att_weight0 = max(W$weights[!t1]),
           ess0 = eff_size((d$wt_v005 * W$weights)[!t1]),
           ps_min1 = min(W$ps[t1]), ps_max1 = max(W$ps[t1]), ps_min0 = min(W$ps[!t1]), ps_max0 = max(W$ps[!t1]),
           n_terms = nrow(b), n_smd_un_gt010 = sum(abs(b$smd_un) > 0.10), n_smd_w_gt010 = sum(abs(b$smd_w) > 0.10),
           max_abs_smd_w = max(abs(b$smd_w)), max_ks_w = max(b$ks_w))
  })
}
balance_primary <- function(W) {
  bal <- balance_table(W) %>% mutate(
    group = case_when(term == "age" ~ "Mother", term == "working" ~ "Mother",
                      term == "wealth_rank" ~ "Household", term == "urban" ~ "Household",
                      term %in% c("multiple", "male") ~ "Child",
                      grepl("^educ_", term) ~ "Education", grepl("^tongue_", term) ~ "Mother tongue",
                      grepl("^marital_", term) ~ "Marital status", grepl("^parity_cat_", term) ~ "Birth order",
                      grepl("^year_", term) ~ "Survey round", grepl("^region_", term) ~ "Department"),
    label = case_when(term == "age" ~ "Age (years)", term == "working" ~ "Worked in last 12 months",
                      term == "wealth_rank" ~ "Wealth (within-round percentile)",
                      term == "urban" ~ "Urban residence", term == "multiple" ~ "Multiple birth",
                      term == "male" ~ "Male",
                      grepl("^educ_", term) ~ sub("^educ_", "", term),
                      grepl("^tongue_", term) ~ sub("Aymara/other native", "Aymara or other native", sub("^tongue_", "", term)),
                      grepl("^marital_", term) ~ sub("in union", "married or cohabiting", sub("^marital_", "", term)),
                      grepl("^parity_cat_", term) ~ sub("4\\+", "4 or more", sub("^parity_cat_", "", term)),
                      grepl("^year_", term) ~ sub("^year_", "", term),
                      grepl("^region_", term) ~ tools::toTitleCase(tolower(sub("^region_", "", term)))))
  stopifnot(!anyNA(bal$group), !anyNA(bal$label))
  bal %>% select(group, label, term, type, smd_un, smd_w, ks_un, ks_w)
}
