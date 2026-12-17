# Derived variables, selection flow and analytic file.

yes <- function(x) !is.na(x) & x == 1
strip_accents <- function(x) {
  x %>% str_trim() %>% iconv(to = "ASCII//TRANSLIT") %>% str_replace_all(" +", " ") %>% str_to_title()
}

# Mother tongue (V131): the code list changed in 2017.
#   2010-2016: 1 Spanish, 2 Quechua, 3 Aymara, 4 other indigenous, 5 foreign
#   2017-2024: 1 Quechua, 2 Aymara, 3-9 Amazonian and other native languages, 10 Castellano,
#              11 Portuguese, 12 other foreign language
mother_tongue <- function(year, code) {
  case_when(
    is.na(code) ~ NA_character_,
    year <= 2016 & code == 1 ~ "Spanish",
    year <= 2016 & code == 2 ~ "Quechua",
    year <= 2016 & code == 3 ~ "Aymara",
    year <= 2016 & code == 4 ~ "Other native",
    year <= 2016 & code == 5 ~ "Foreign",
    year >= 2017 & code == 10 ~ "Spanish",
    year >= 2017 & code == 1 ~ "Quechua",
    year >= 2017 & code == 2 ~ "Aymara",
    year >= 2017 & code %in% 3:9 ~ "Other native",
    year >= 2017 & code %in% 11:12 ~ "Foreign",
    TRUE ~ "UNMAPPED"
  )
}

# rounds: list of data frames from read_round(); wealth_2012: score from recompute_wealth_2012()
derive_variables <- function(rounds, wealth_2012) {
  births <- bind_rows(rounds) %>%
    mutate(
      id = row_number(),
      # insurance of the mother at the interview (defines the population)
      other_ins = yes(v481d) | yes(v481e) | yes(v481f) | yes(v481h) | yes(v481x),
      no_other_ins = !is.na(v481d) & !is.na(v481e) & !is.na(v481f) & !is.na(v481h) &
        !is.na(v481x) & !other_ins,
      insurance = case_when(
        v481 == 0 & no_other_ins ~ "None",
        v481 == 1 & yes(v481g) & no_other_ins ~ "SIS only",
        v481 == 1 & (other_ins) ~ "Other insurance",
        TRUE ~ "Missing/other"
      ),
      tto_interview = case_when(insurance == "SIS only" ~ 1, insurance == "None" ~ 0),
      # EXPOSURE: SIS affiliation during the pregnancy of the last birth
      tto = case_when(!is.na(tto_interview) & s413 == 1 ~ 1, !is.na(tto_interview) & s413 == 0 ~ 0),
      # covariates
      age = v012,
      region = strip_accents(v024_lab),
      urban = case_when(v025 == 1 ~ 1, v025 == 2 ~ 0),
      educ = factor(v106, levels = 0:3, labels = c("None", "Primary", "Secondary", "Higher")),
      working = case_when(v731 == 0 ~ 0, v731 %in% 1:3 ~ 1),
      marital = factor(v502, levels = c(1, 2, 0),
                       labels = c("Currently in union", "Formerly in union", "Never in union")),
      tongue_detail = mother_tongue(year, v131),
      tongue = factor(case_when(
        tongue_detail %in% c("Aymara", "Other native") ~ "Aymara/other native",
        tongue_detail %in% c("Spanish", "Quechua") ~ tongue_detail
      ), levels = c("Spanish", "Quechua", "Aymara/other native")),
      wealth_q = factor(v190, levels = 1:5, labels = c("Q1 (poorest)", "Q2", "Q3", "Q4", "Q5 (richest)")),
      wealth_score = if_else(year <= 2017, v191 / 1e5, v191),   # published with a factor 1e5 in 2010-2017
      multiple = case_when(b0 == 0 ~ 0, b0 > 0 ~ 1),
      male = case_when(b4 == 1 ~ 1, b4 == 2 ~ 0),
      parity_cat = factor(case_when(bord == 1 ~ "1", bord == 2 ~ "2", bord == 3 ~ "3",
                                    bord >= 4 ~ "4+"), levels = c("1", "2", "3", "4+")),
      # outcome (b5: 1 alive, 0 dead; b7: age at death in months; v008 - b3: age in months)
      dead = case_when(b5 == 0 ~ 1, b5 == 1 ~ 0),
      age_death_m = if_else(dead == 1, b7, NA_real_),
      age_m = v008 - b3,
      # survey design: PSU = round-V021; stratum = round-department-area until 2017 (V022 is not the
      # sampling stratum in those rounds) and round-V022 from 2018
      psu = paste0(year, "-", v021),
      strata = if_else(year <= 2017, paste0(year, "-", region, "-", urban), paste0(year, "-", v022)),
      wt_v005 = v005 / 1e6,
      regime = if_else(year <= 2014, "2010-2014", "2015-2024")
    ) %>%
    # 2012: households with a truncated wealth score (all in the published poorest quintile) rank
    # below every published score of the round, ordered by the recomputed score
    mutate(wealth_trunc = year == 2012 & is.na(wealth_score) & !is.na(v190) & v190 == 1,
           hhid = str_trim(str_sub(caseid, 1, -4))) %>%
    left_join(wealth_2012 %>% select(year, hhid, wealth_re), by = c("year", "hhid")) %>%
    group_by(year) %>%
    # weighted percentile rank of the wealth score within the round (comparable across rounds)
    mutate(wealth_rank = {
      k1 <- if_else(wealth_trunc, 0, 1)
      k2 <- if_else(wealth_trunc, wealth_re, wealth_score)
      ok <- !is.na(k2) & !is.na(wt_v005)
      o <- order(k1, k2); r <- rep(NA_real_, n())
      cw <- cumsum(ifelse(ok[o], wt_v005[o], 0)) / sum(wt_v005[ok])
      r[o] <- cw; r[!ok] <- NA; r
    }) %>%
    ungroup()
  stopifnot(!any(births$tongue_detail == "UNMAPPED", na.rm = TRUE))
  births
}

# ---- Selection flow, one per age window (12 months: primary; 23 and 35: sensitivity) -----------
selection_steps <- function(window) {
  s <- list(
    "1 Births in the 5 years before the interview (REC41)" = function(d) d,
    "2 Last live birth (midx = 1)" = function(d) filter(d, midx == 1),
    "3 Child aged W months or less at the interview (v008 - b3 <= W)" = function(d) filter(d, !is.na(age_m), age_m <= window),
    "4 Completed women's interview (v015 = 1)" = function(d) filter(d, v015 == 1),
    "5 Mother aged 15 or older (v012 >= 15)" = function(d) filter(d, v012 >= 15),
    "6 Mother tongue not foreign (missing kept)" = function(d) filter(d, is.na(tongue_detail) | tongue_detail != "Foreign"),
    "7 SIS only or no insurance at the interview" = function(d) filter(d, !is.na(tto_interview)),
    "8 SIS affiliation during pregnancy recorded (S413; not asked by telephone in 2020-2021)" = function(d) filter(d, !is.na(tto)),
    "9 Complete design variables (PSU, stratum, weight)" = function(d) filter(d, !is.na(v021), !is.na(strata), !is.na(wt_v005), wt_v005 > 0),
    "10 Complete outcome and follow-up time" = function(d) filter(d, !is.na(dead), dead == 0 | !is.na(age_death_m)),
    "11 Complete propensity-score covariates (analytic sample)" = function(d) filter(d, if_all(all_of(PS_COVS), ~ !is.na(.x)))
  )
  names(s) <- str_replace_all(names(s), "\\bW\\b", as.character(window))
  s
}
apply_steps <- function(d, steps) reduce(steps, function(d, f) f(d), .init = d)

selection_flow <- function(births) {
  one <- function(window) {
    steps <- selection_steps(window); cur <- births; out <- list()
    for (k in seq_along(steps)) {
      cur <- steps[[k]](cur)
      out[[k]] <- cur %>% count(year) %>% mutate(step = names(steps)[k])
    }
    bind_rows(out) %>%
      mutate(year = as.character(year)) %>%
      bind_rows(bind_rows(out) %>% group_by(step) %>% summarise(n = sum(n)) %>% mutate(year = "Total")) %>%
      mutate(version = paste("window", window), step_no = as.integer(str_extract(step, "^\\d+"))) %>%
      arrange(step_no, year) %>%
      select(version, step_no, step, year, n)
  }
  map_dfr(WINDOWS, one)
}

# Analytic file: the widest window, with the narrowest window that contains each child.
build_analytic <- function(births, flow) {
  a <- apply_steps(births, selection_steps(max(WINDOWS))) %>%
    mutate(window = case_when(age_m <= 12 ~ 12, age_m <= 23 ~ 23, TRUE ~ 35))
  stopifnot(nrow(a) == flow$n[flow$version == "window 35" & flow$step_no == 11 & flow$year == "Total"])
  a
}

# ---- Missing data ------------------------------------------------------------------------------
# Population: children of flow step 7 of the primary window. Returns four tables.
missing_data <- function(births, analytic) {
  d <- apply_steps(births, selection_steps(12)[1:7]) %>%
    mutate(s413_missing = is.na(s413), any_ps_missing = !complete.cases(across(all_of(PS_COVS))))
  exposure <- d %>% group_by(year) %>%
    summarise(n = n(), without_s413 = sum(is.na(s413)), not_in_rec94 = sum(is.na(in_rec94)))
  # S413 is missing only in the telephone interviews of 2020-2021
  stopifnot(all(exposure$without_s413[!exposure$year %in% 2020:2021] == 0))

  by_year <- d %>% mutate(year = as.character(year)) %>%
    bind_rows(d %>% mutate(year = "Total")) %>%
    group_by(year) %>%
    summarise(n = n(),
              n_with_s413 = sum(!s413_missing),
              any_ps_missing_with_s413 = sum(any_ps_missing & !s413_missing),
              both_missing = sum(any_ps_missing & s413_missing),
              tongue_missing = sum(is.na(tongue)), working_missing = sum(is.na(working)),
              marital_missing = sum(is.na(marital)),
              s413_missing = sum(s413_missing),
              any_ps_missing = sum(any_ps_missing)) %>%
    mutate(s413_missing_pct = round(100 * s413_missing / n, 2),
           any_ps_missing_pct = round(100 * any_ps_missing / n, 2),
           any_ps_missing_with_s413_pct = round(100 * any_ps_missing_with_s413 / n_with_s413, 2)) %>%
    select(year, n, s413_missing, s413_missing_pct, any_ps_missing, any_ps_missing_pct,
           tongue_missing, working_missing, marital_missing, both_missing,
           n_with_s413, any_ps_missing_with_s413, any_ps_missing_with_s413_pct)

  miss_one <- function(x, population) {
    bind_rows(
      map_dfr(c("s413", PS_COVS), function(v) tibble(variable = v, year = "Total", n = nrow(x),
                                                     n_missing = sum(is.na(x[[v]])))),
      x %>% mutate(year = as.character(year)) %>% group_by(year) %>%
        summarise(n = n(), n_missing = sum(any_ps_missing)) %>% mutate(variable = "any PS covariate"),
      tibble(variable = "any PS covariate", year = "Total", n = nrow(x), n_missing = sum(x$any_ps_missing))
    ) %>% mutate(population = population)
  }
  by_covariate <- bind_rows(miss_one(d, "step 7: SIS only or no insurance at the interview"),
                            miss_one(filter(d, !s413_missing), "step 7 with S413 recorded")) %>%
    filter(!(population == "step 7 with S413 recorded" & variable == "s413")) %>%
    mutate(pct_missing = round(100 * n_missing / n, 2)) %>%
    select(population, variable, year, n, n_missing, pct_missing)

  truncated <- analytic %>% filter(window == 12) %>% group_by(year) %>%
    summarise(n = n(), wealth_truncated = sum(wealth_trunc),
              truncated_without_recomputed_score = sum(wealth_trunc & is.na(wealth_re))) %>%
    filter(wealth_truncated > 0)
  list(exposure_missing_by_year = exposure, missing_by_year = by_year,
       missing_ps_covariates = by_covariate, wealth_truncated_2012 = truncated)
}
