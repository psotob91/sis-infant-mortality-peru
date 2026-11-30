# analysis_v2 — step 2: missing data in the propensity-score covariates (F2-02).
# Computed and written BEFORE any effect is estimated. Rule fixed in advance (F2-02):
#   < 5 % of cases with any missing PS covariate -> complete cases;
#   >= 5 %                                         -> multiple imputation (mice, m = 20).

source(here::here("analysis_v2", "R", "00_setup.R"))
d <- readRDS(file.path(DATA_DIR, "sample_v2_before_cc.rds"))
PS_COVS <- c("age", "region", "urban", "educ", "working", "tongue", "wealth_rank",
             "marital", "year", "multiple", "parity_cat", "male")

any_miss <- !complete.cases(d[, PS_COVS])
by_var <- map_dfr(PS_COVS, function(v) tibble(variable = v, n_missing = sum(is.na(d[[v]]))))
by_year <- d %>% mutate(any_missing = any_miss) %>% group_by(year) %>%
  summarise(n = n(), n_any_missing = sum(any_missing), n_tongue_missing = sum(is.na(tongue)),
            n_working_missing = sum(is.na(working)), n_marital_missing = sum(is.na(marital)))

miss <- bind_rows(
  by_var %>% mutate(scope = "variable", year = "Total", n = nrow(d)),
  by_year %>% transmute(scope = "any covariate", variable = "any", year = as.character(year), n,
                        n_missing = n_any_missing),
  tibble(scope = "any covariate", variable = "any", year = "Total", n = nrow(d), n_missing = sum(any_miss))
) %>% mutate(pct_missing = round(100 * n_missing / n, 2)) %>% select(scope, variable, year, n, n_missing, pct_missing)

write_csv(miss, file.path(RES_DIR, "missing_ps_covariates.csv"))
write_csv(by_year, file.path(RES_DIR, "missing_by_year.csv"))

pct <- 100 * mean(any_miss)
rule <- if (pct < 5) "complete cases" else "multiple imputation (mice, m = 20)"
writeLines(c(sprintf("pct_any_missing=%.3f", pct), paste0("rule_result=", rule)),
           file.path(RES_DIR, "missing_rule.txt"))
message(sprintf("F2-02: %.2f %% of cases have a missing PS covariate -> %s", pct, rule))
