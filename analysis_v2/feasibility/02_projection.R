# Feasibility — PROJECTED precision of the log RR (neonatal and 12-month) for scenarios of years.
# This is a projection, not an estimate: SE(log RR) ~ k * sqrt(1/d0 + 1/d1), with d0 and d1 the
# unweighted deaths in the uninsured and SIS-only groups and k calibrated so that the formula
# reproduces the SE observed in scenario (a) 2016-2022 (primary MI analysis, bootstrap SE). k
# absorbs the design effect, the weighting and the propensity-score adjustment; the projection
# assumes they stay the same in the added years (2009-2014 have about half the sample per year and
# a different SIS eligibility regime, so this is optimistic for those years).
source(here::here("analysis_v2", "R", "00_setup.R"))
OUT <- file.path(RES_DIR, "feasibility")
cnt <- read_csv(file.path(OUT, "counts_by_year.csv"), show_col_types = FALSE) %>%
  filter(!startsWith(year, "Total")) %>% mutate(year = as.integer(year))
mi <- read_csv(file.path(RES_DIR, "effects_v2_mi.csv"), show_col_types = FALSE)

scen <- list(
  "a 2016-2022 (current)" = 2016:2022,
  "b 2009-2022" = 2009:2022,
  "c 2009-2024" = 2009:2024,
  "d 2015-2024 (after DL 1164)" = 2015:2024,
  "d' 2014-2024 (2014 transition included)" = 2014:2024)

base <- cnt %>% filter(year %in% scen[[1]])
k_neo <- mi$logrr_se[mi$time == 1] / sqrt(1 / sum(base$neo_none) + 1 / sum(base$neo_sis))
k_d12 <- mi$logrr_se[mi$time == 12] / sqrt(1 / sum(base$d12_none) + 1 / sum(base$d12_sis))

proj <- imap_dfr(scen, function(yrs, nm) {
  s <- cnt %>% filter(year %in% yrs)
  tibble(scenario = nm, years = paste(range(yrs), collapse = "-"), children = sum(s$children),
         n_none = sum(s$n_none), n_sis = sum(s$n_sis),
         neo_none = sum(s$neo_none), neo_sis = sum(s$neo_sis),
         d12_none = sum(s$d12_none), d12_sis = sum(s$d12_sis),
         se_logrr_neo = k_neo * sqrt(1 / sum(s$neo_none) + 1 / sum(s$neo_sis)),
         se_logrr_d12 = k_d12 * sqrt(1 / sum(s$d12_none) + 1 / sum(s$d12_sis)))
}) %>%
  mutate(ci_ratio_neo = exp(2 * 1.96 * se_logrr_neo),     # upper/lower limit of a 95% CI for the RR
         ci_ratio_d12 = exp(2 * 1.96 * se_logrr_d12),
         se_rel_to_a_neo = se_logrr_neo / se_logrr_neo[1],
         se_rel_to_a_d12 = se_logrr_d12 / se_logrr_d12[1],
         k_neo = k_neo, k_d12 = k_d12)
write_csv(proj, file.path(OUT, "precision_projection.csv"))
print(proj %>% select(scenario, neo_none, neo_sis, d12_none, d12_sis, se_logrr_neo, se_logrr_d12,
                      ci_ratio_neo, ci_ratio_d12, se_rel_to_a_neo, se_rel_to_a_d12), width = 200)
