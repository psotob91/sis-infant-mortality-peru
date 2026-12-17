# Tables of the article (CSV) and the function that writes every result.

GRP_TABLE <- c("Not affiliated to SIS during pregnancy", "Affiliated to SIS during pregnancy")   # tto = 0, 1
fx <- function(x, k = 2) formatC(round(x, k), format = "f", digits = k)
ci_txt <- function(e, lo, hi, k = 2) paste0(fx(e, k), " (", fx(lo, k), " to ", fx(hi, k), ")")

# Deaths by the end of month m (b7 <= m - 1) and group, by set of rounds (12-month window).
deaths_by_month <- function(sets) {
  imap_dfr(sets, function(A, s) {
    x <- A$d
    map_dfr(1:12, function(m) {
      dm <- x$dead == 1 & x$age_death_m <= m - 1
      tibble(subset = s, time = m, n0 = sum(x$tto == 0), n1 = sum(x$tto == 1),
             deaths0 = sum(dm & x$tto == 0), deaths1 = sum(dm & x$tto == 1))
    })
  })
}
format_effects <- function(x, deaths) {
  stopifnot(!anyNA(x$rr_bc_lo))
  x %>% left_join(deaths, by = c("subset", "time")) %>%
    transmute(subset, subset_label = SUBSET_LAB[subset], window, time,
              outcome = if_else(time == 1, "Neonatal mortality (first month)", paste0("Mortality by ", time, " months")),
              n0, n1, deaths0, deaths1,
              risk0 = 1000 * risk0, risk0_lo = 1000 * risk0_bc_lo, risk0_hi = 1000 * risk0_bc_hi,
              risk1 = 1000 * risk1, risk1_lo = 1000 * risk1_bc_lo, risk1_hi = 1000 * risk1_bc_hi,
              rr, rr_lo = rr_bc_lo, rr_hi = rr_bc_hi,
              rd = 1000 * rd, rd_lo = 1000 * rd_bc_lo, rd_hi = 1000 * rd_bc_hi,
              reps_ok, interval = "bias-corrected percentile, Rao-Wu design bootstrap",
              risk0_txt = ci_txt(risk0, risk0_lo, risk0_hi), risk1_txt = ci_txt(risk1, risk1_lo, risk1_hi),
              rr_txt = ci_txt(rr, rr_lo, rr_hi), rd_txt = ci_txt(rd, rd_lo, rd_hi))
}
# Table 2: months 1, 6 and 12 in the four sets of rounds. Table S1: months 1-12, primary analysis.
table2_effects <- function(effects, deaths) {
  effects %>% filter(window == 12, time %in% c(1, 6, 12)) %>%
    arrange(match(subset, names(SUBSETS)), time) %>% format_effects(deaths)
}
tableS1_effects <- function(effects, deaths) {
  effects %>% filter(window == 12, subset == "2010-2024") %>% arrange(time) %>% format_effects(deaths)
}

# Table 1 (characteristics) and unadjusted outcomes by exposure group: unweighted n (weighted %) or
# weighted mean ± weighted SD.
table1_and_outcomes <- function(d) {
  options(survey.lonely.psu = "adjust")
  missing_level <- function(f) if (anyNA(f)) forcats::fct_na_value_to_level(f, "Missing") else f
  d <- d %>% mutate(
    group = factor(tto, levels = 0:1, labels = GRP_TABLE),
    age_group = cut(age, c(14, 19, 24, 29, 34, 39, 44, 49),
                    labels = c("15-19", "20-24", "25-29", "30-34", "35-39", "40-44", "45-49")),
    area = factor(urban, 0:1, c("Rural", "Urban")),
    department = factor(as.character(region)),
    working_f = factor(working, 0:1, c("Not working", "Working")),
    tongue_f = factor(tongue, c("Spanish", "Quechua", "Aymara/other native"),
                      c("Spanish", "Quechua", "Aymara or other native language")),
    wealth_q_f = missing_level(factor(wealth_q, levels(wealth_q), c("Q1 (poorest)", "Q2", "Q3", "Q4", "Q5 (richest)"))),
    marital_f = factor(marital, levels(marital), c("Currently married or cohabiting", "Formerly married or cohabiting",
                                                   "Never married or cohabiting")),
    insurance_f = factor(insurance, c("SIS only", "None"), c("SIS only", "No health insurance")),
    regime_f = factor(regime, c("2010-2014", "2015-2024")),
    round_f = factor(as.character(year)),
    birth_type = factor(multiple, 0:1, c("Single birth", "Multiple birth")),
    sex = factor(male, 0:1, c("Female", "Male")),
    neonatal = factor(as.numeric(dead == 1 & age_death_m == 0), 0:1),
    dead12 = factor(as.numeric(dead == 1 & age_death_m <= 11), 0:1),
    fu12 = if_else(dead == 1 & age_death_m <= 11, age_death_m, pmin(age_m, 12)))
  stopifnot(!anyNA(d$insurance_f), !anyNA(d$regime_f))
  des <- survey::svydesign(ids = ~psu, strata = ~strata, weights = ~wt_v005, data = d, nest = TRUE)
  hdr <- paste0(levels(d$group), "\nn = ", table(d$group), " (",
                round(prop.table(survey::svytable(~group, des)) * 100, 1), "%)")
  cat_rows <- function(var, label) {
    tab_n <- table(d[[var]], d$group)
    tab_p <- prop.table(survey::svytable(as.formula(paste0("~", var, "+group")), des), 2) * 100
    lv <- rownames(tab_n)
    lv <- lv[lv %in% rownames(tab_p)]
    cell <- function(g) paste0(format(tab_n[lv, g], big.mark = ",", trim = TRUE), " (", fx(tab_p[lv, g], 1), ")")
    bind_rows(tibble(Characteristic = label, a = "", b = ""), tibble(Characteristic = lv, a = cell(1), b = cell(2)))
  }
  cont_row <- function(var, label, k = 1) {
    m <- survey::svyby(as.formula(paste0("~", var)), ~group, des, survey::svymean)
    v <- survey::svyby(as.formula(paste0("~", var)), ~group, des, survey::svyvar)
    f <- function(x) formatC(x, format = "f", digits = k, big.mark = ",")
    tibble(Characteristic = label, a = paste0(f(m[1, 2]), " ± ", f(sqrt(v[1, 2]))),
           b = paste0(f(m[2, 2]), " ± ", f(sqrt(v[2, 2]))))
  }
  t1 <- bind_rows(
    cont_row("age", "Maternal age (years)"),
    cat_rows("age_group", "Maternal age group (years)"),
    cat_rows("department", "Department"),
    cat_rows("area", "Area of residence"),
    cat_rows("educ", "Educational attainment"),
    cat_rows("working_f", "Mother worked in the last 12 months"),
    cat_rows("tongue_f", "Mother tongue"),
    cont_row("wealth_rank", "Household wealth, within-round percentile (0-1)", 2),
    cat_rows("wealth_q_f", "Household wealth quintile (published by INEI for each round)"),
    cat_rows("marital_f", "Marital status"),
    cat_rows("insurance_f", "Health insurance at the interview"),
    cat_rows("regime_f", "SIS eligibility regime (survey round)"),
    cat_rows("round_f", "Survey round"),
    cont_row("age_m", "Child age at the interview (completed months)"),
    cat_rows("birth_type", "Type of birth"),
    cat_rows("parity_cat", "Birth order"),
    cat_rows("sex", "Sex of the child"))
  follow_up <- function(g) {
    x <- d$fu12[d$group == g]
    c(sprintf("%.1f ± %.1f", mean(x), sd(x)),
      sprintf("%.1f (%.1f, %.1f)", median(x), quantile(x, .25), quantile(x, .75)), sprintf("%.1f, %.1f", min(x), max(x)))
  }
  event_row <- function(var, label) cat_rows(var, "x") %>% filter(Characteristic == "1") %>% mutate(Characteristic = label)
  crude <- bind_rows(
    event_row("neonatal", "Died in the first month (b7 = 0)"),
    event_row("dead12", "Died before 12 months (b7 <= 11)"),
    tibble(Characteristic = "Observation time (months, censored at 12)", a = "", b = ""),
    tibble(Characteristic = c("Mean ± SD", "Median (IQR)", "Range"), a = follow_up(GRP_TABLE[1]), b = follow_up(GRP_TABLE[2])))
  names(t1) <- names(crude) <- c("Characteristic", hdr)
  list(table1 = t1, crude_outcomes = crude)
}

# Data behind the forest plot: primary analysis, regimes and age windows, at months 1 and 12.
FOREST_ROWS <- tibble::tribble(
  ~analysis, ~subset, ~window, ~section, ~label,
  "primary", "2010-2024", 12, "", "Primary: rounds 2010–2024",
  "r2010_2014", "2010-2014", 12, "SIS eligibility regime", "Rounds 2010–2014",
  "r2015_2024", "2015-2024", 12, "SIS eligibility regime", "Rounds 2015–2024",
  "r2015_2019", "2015-2019", 12, "SIS eligibility regime", "Rounds 2015–2019",
  "w23", "2010-2024", 23, "Age at the interview (rounds 2010–2024)", "Aged 23 months or less",
  "w35", "2010-2024", 35, "Age at the interview (rounds 2010–2024)", "Aged 35 months or less")
events_by_group <- function(analysis_sets) {
  analysis_sets %>% transmute(subset, window, n = n0 + n1, n0, n1, neonatal_deaths0, neonatal_deaths1,
                              deaths12_0, deaths12_1, person_months)
}
forest_data <- function(effects, events) {
  fo <- FOREST_ROWS %>% crossing(month = c(1, 12)) %>%
    left_join(effects, by = c("subset", "window", "month" = "time")) %>%
    left_join(events, by = c("subset", "window")) %>%
    transmute(outcome = if_else(month == 1, "Neonatal mortality (first month)", "Mortality by 12 months"),
              month, analysis, subset, window, section, analysis_label = label, n, n0, n1,
              deaths0 = if_else(month == 1, neonatal_deaths0, deaths12_0),
              deaths1 = if_else(month == 1, neonatal_deaths1, deaths12_1),
              risk0 = 1000 * risk0, risk1 = 1000 * risk1,
              rr, rr_lo = rr_bc_lo, rr_hi = rr_bc_hi, rd = 1000 * rd, rd_lo = 1000 * rd_bc_lo,
              rd_hi = 1000 * rd_bc_hi,
              rr_pct_lo, rr_pct_hi, rd_pct_lo = 1000 * rd_pct_lo, rd_pct_hi = 1000 * rd_pct_hi,
              rr_lo_mest, rr_hi_mest, rd_lo_mest = 1000 * rd_lo_mest, rd_hi_mest = 1000 * rd_hi_mest,
              reps_ok)
  stopifnot(nrow(fo) == 12, !anyNA(fo$rr_lo), !anyNA(fo$n))
  fo
}

# Write a named list of data frames as <dir>/<name>.csv; returns the paths.
write_results <- function(tables, dir) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  f <- file.path(dir, paste0(names(tables), ".csv"))
  walk2(tables, f, ~ write_csv(.x, .y, na = "NA"))
  f
}
