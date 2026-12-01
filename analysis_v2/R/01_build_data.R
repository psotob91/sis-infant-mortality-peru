# analysis_v2 — step 1: read ENDES 2009-2024 modules (F2-22; 2016-2022 until 30 Nov 2026), build the analytic file, and record
# the selection flow (F2-05) together with a replication of the v1 flow (n = 95 644).
#
# Corrections implemented here:
#   H3  / R1-08  mother tongue recoded from the numeric code of each round (2016 uses a
#                different code list than 2017-2022; v1 matched label strings and sent every
#                "Castellano" speaker of 2019-2022 to "Aymara/other").
#   H12 / R1-08  parity = birth order (bord), not the order within a multiple birth.
#   H9  / R1-08  wealth: v191 is on a x1e5 scale in 2016-2017 and on a unit scale from 2018;
#                both the INEI per-round quintile (v190) and a within-round rank are kept.
#   H14          modules are read with a case-insensitive helper; no stray code.
#   H2  / F2-17  population: last live birth aged 12 completed months or less at the interview
#                (F2-17 replaces R1-06, which had kept 0-59 months).

source(here::here("analysis_v2", "R", "00_setup.R"))

# ---- 1. Read modules --------------------------------------------------------------------
read_year <- function(y) {
  w <- read_endes(y, "REC0111", c("caseid", "v001", "v002", "v005", "v005a", "v008", "v012",
                                  "v013", "v015", "v021", "v022", "v023", "v024", "v025",
                                  "v106", "v131", "v190", "v191"))
  b <- read_endes(y, "REC21", c("caseid", "bidx", "bord", "b0", "b3", "b4", "b5", "b7"))
  m <- read_endes(y, "REC41", c("caseid", "midx"))
  i <- read_endes(y, "REC42", c("caseid", "v481", "v481d", "v481e", "v481f", "v481g",
                                "v481h", "v481x"))
  r <- read_endes(y, "RE516171", c("caseid", "v502", "v731"))
  # Labels kept only where v1 used them (replication of the v1 flow).
  w_lab <- w %>% transmute(caseid, v015_lab = lab(v015), v013_lab = lab(v013),
                           v131_lab = lab(v131), v024_lab = lab(v024), v025_lab = lab(v025))
  i_lab <- i %>% transmute(caseid, across(c(v481, v481d, v481e, v481f, v481g, v481h, v481x),
                                          lab, .names = "{.col}_lab"))
  m %>%
    left_join(b, by = c("caseid", "midx" = "bidx", "year")) %>%
    left_join(w, by = c("caseid", "year")) %>%
    left_join(w_lab, by = "caseid") %>%
    left_join(i, by = c("caseid", "year")) %>%
    left_join(i_lab, by = "caseid") %>%
    left_join(r, by = c("caseid", "year")) %>%
    mutate(across(c(midx, bord, b0, b3, b4, b5, b7, v005, v005a, v008, v012, v013, v015,
                    v021, v022, v023, v024, v025, v106, v131, v190, v191, v481, v481d, v481e,
                    v481f, v481g, v481h, v481x, v502, v731), num))
}
births <- map_dfr(YEARS, read_year)

# ---- 2. Derived variables (v2) ----------------------------------------------------------
yes <- function(x) !is.na(x) & x == 1

# Mother tongue (v131): code lists differ by round.
#   2016: 1 Spanish, 2 Quechua, 3 Aymara, 4 other indigenous, 5 foreign.
#   2017-2022: 1 Quechua, 2 Aymara, 3-9 Amazonian/other native languages, 10 Castellano,
#              11 Portuguese, 12 other foreign language.
tongue4 <- function(year, code) {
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

strip_acc <- function(x) {
  x %>% str_trim() %>% iconv(to = "ASCII//TRANSLIT") %>% str_replace_all(" +", " ") %>%
    str_to_title()
}

births <- births %>%
  mutate(
    id = row_number(),
    # exposure: mother's insurance at interview
    other_ins = yes(v481d) | yes(v481e) | yes(v481f) | yes(v481h) | yes(v481x),
    no_other_ins = !is.na(v481d) & !is.na(v481e) & !is.na(v481f) & !is.na(v481h) &
      !is.na(v481x) & !other_ins,
    exposure = case_when(
      v481 == 0 & no_other_ins ~ "None",
      v481 == 1 & yes(v481g) & no_other_ins ~ "SIS only",
      v481 == 1 & (other_ins) ~ "Other insurance",
      TRUE ~ "Missing/other"
    ),
    tto = case_when(exposure == "SIS only" ~ 1, exposure == "None" ~ 0),
    # covariates
    age = v012,
    region = strip_acc(v024_lab),
    urban = case_when(v025 == 1 ~ 1, v025 == 2 ~ 0),
    educ = factor(v106, levels = 0:3, labels = c("None", "Primary", "Secondary", "Higher")),
    working = case_when(v731 == 0 ~ 0, v731 %in% 1:3 ~ 1),
    marital = factor(v502, levels = c(1, 2, 0),
                     labels = c("Currently in union", "Formerly in union", "Never in union")),
    tongue_detail = tongue4(year, v131),
    tongue = factor(case_when(
      tongue_detail %in% c("Aymara", "Other native") ~ "Aymara/other native",
      tongue_detail %in% c("Spanish", "Quechua") ~ tongue_detail
    ), levels = c("Spanish", "Quechua", "Aymara/other native")),
    wealth_q = factor(v190, levels = 1:5, labels = c("Q1 (poorest)", "Q2", "Q3", "Q4", "Q5 (richest)")),
    wealth_score = if_else(year <= 2017, v191 / 1e5, v191),   # harmonised scale (x1e5 in 2009-2017)
    multiple = case_when(b0 == 0 ~ 0, b0 > 0 ~ 1),
    male = case_when(b4 == 1 ~ 1, b4 == 2 ~ 0),
    parity = bord,
    parity_cat = factor(case_when(bord == 1 ~ "1", bord == 2 ~ "2", bord == 3 ~ "3",
                                  bord >= 4 ~ "4+"), levels = c("1", "2", "3", "4+")),
    # outcome ingredients (b5: 1 alive, 0 dead; b7 age at death in months; v008 - b3 age in months)
    dead = case_when(b5 == 0 ~ 1, b5 == 1 ~ 0),
    age_death_m = if_else(dead == 1, b7, NA_real_),
    age_m = v008 - b3,
    # survey design (pooled): PSU = year-v021; strata = year-department-area for 2016-2017
    # (v022 is not the sampling stratum in those rounds) and year-v022 from 2018, as in v1.
    psu = paste0(year, "-", v021),
    strata = if_else(year <= 2017,
                     paste0(year, "-", region, "-", urban),
                     paste0(year, "-", v022)),
    wt_v005 = v005 / 1e6,
    # SIS eligibility regime (F2-20/F2-22): SISFOH poverty targeting until 2014; pregnant women and
    # children under 5 without other insurance from DL 1164 (Dec 2013; DS 305-2014-EF from 2015)
    era = if_else(year <= 2014, "2009-2014", "2015-2024")
  ) %>%
  # 2012: V191 (and HV271 in RECH23) is truncated by INEI: scores below -99,999 are stored as
  # missing, i.e. the whole poorest part of the distribution (all have V190 = 1, the INEI poorest
  # quintile, which is complete). They are the lowest scores, so they are placed at the bottom of
  # the 2012 ranking, tied at the mid-point of their block (proposal F2-23).
  mutate(wealth_trunc = year == 2012 & is.na(wealth_score) & !is.na(v190) & v190 == 1) %>%
  group_by(year) %>%
  # within-round weighted percentile rank of the wealth score (comparable across rounds)
  mutate(wealth_rank = {
    s <- if_else(wealth_trunc, -Inf, wealth_score)
    o <- order(s); r <- rep(NA_real_, n())
    ok <- !is.na(s) & !is.na(wt_v005)
    cw <- cumsum(ifelse(ok[o], wt_v005[o], 0)) / sum(wt_v005[ok])
    r[o] <- cw
    blk <- ok & wealth_trunc
    if (any(blk)) r[blk] <- 0.5 * sum(wt_v005[blk]) / sum(wt_v005[ok])   # tied mid-rank of the block
    r[!ok] <- NA; r
  }) %>%
  ungroup()

stopifnot(!any(births$tongue_detail == "UNMAPPED", na.rm = TRUE))

# ---- 3. v2 selection flow (F2-05) -------------------------------------------------------
PS_COVS <- c("age", "region", "urban", "educ", "working", "tongue", "wealth_rank",
             "marital", "year", "multiple", "parity_cat", "male")

steps_v2 <- list(
  "1 Births in the 5 years before the interview (REC41)" = function(d) d,
  "2 Last live birth (midx = 1)" = function(d) filter(d, midx == 1),
  # F2-17 (investigator, 2026-11-30, replaces R1-06): children aged 12 completed months or less at
  # the interview (v008 - b3 <= 12), alive or dead, i.e. born in the last year. Reduces the
  # selection by replacement fertility of the last-birth design and the gap between birth and
  # the measurement of insurance at the interview (H2, H5).
  "3 Child aged 12 months or less at the interview (v008 - b3 <= 12)" = function(d) filter(d, !is.na(age_m), age_m <= 12),
  "4 Completed women's interview (v015 = 1)" = function(d) filter(d, v015 == 1),
  "5 Mother aged 15 or older (v012 >= 15)" = function(d) filter(d, v012 >= 15),
  "6 Mother tongue not foreign (missing kept)" = function(d) filter(d, is.na(tongue_detail) | tongue_detail != "Foreign"),
  "7 SIS only or no insurance" = function(d) filter(d, !is.na(tto)),
  "8 Complete design variables (PSU, stratum, weight)" = function(d) filter(d, !is.na(v021), !is.na(strata), !is.na(wt_v005), wt_v005 > 0),
  "9 Complete outcome and follow-up time" = function(d) filter(d, !is.na(dead), dead == 0 | !is.na(age_death_m)),
  # Investigator's chat decision 10 (2026-11-30): multiple imputation is the primary analysis,
  # so nobody is excluded for missing PS covariates; complete cases are a sensitivity analysis.
  "10 Analytic sample (missing mother tongue or work status multiply imputed)" = function(d) d,
  "11 Sensitivity analysis: complete propensity-score covariates" = function(d) filter(d, if_all(all_of(PS_COVS), ~ !is.na(.x)))
)

run_flow <- function(d, steps, version) {
  out <- list(); cur <- d
  for (k in seq_along(steps)) {
    cur <- steps[[k]](cur)
    out[[k]] <- cur %>% count(year) %>% mutate(step = names(steps)[k])
  }
  bind_rows(out) %>%
    mutate(year = as.character(year)) %>%
    bind_rows(bind_rows(out) %>% group_by(step) %>% summarise(n = sum(n)) %>% mutate(year = "Total")) %>%
    mutate(version = version, step_no = as.integer(str_extract(step, "^\\d+"))) %>%
    arrange(step_no, year) %>%
    select(version, step_no, step, year, n)
}

flow_v2 <- run_flow(births, steps_v2, "v2")
sample_v2_all <- reduce(steps_v2[1:9], function(d, f) f(d), .init = births)   # before step 10 (complete covariates)

# ---- 4. Replication of the v1 flow (target n = 95 644) ----------------------------------
v1_yes <- c("Si", "Sí", "Yes")
births_v1 <- births %>% filter(year %in% V1_YEARS) %>%   # v1 used 2016-2022 only
  mutate(
    v1_edadg = case_when(
      v013_lab %in% c("De 15 a 19 años de edad", "15-19", "De 20 a 24 años de edad", "20-24",
                      "De 25 a 29 años de edad", "25-29", "De 30 a 34 años de edad", "30-34",
                      "De 35 a 39 años de edad", "35-39", "De 40 a 44 años de edad", "40-44",
                      "De 45 a 49 años de edad", "45-49") ~ "15-49",
      v013_lab %in% c("De 12 a 14 años de edad", "12-14") ~ "12-14"),
    v1_seguro = case_when(v481_lab == "No" ~ "No", v481_lab %in% v1_yes ~ "Si"),
    v1_sis = case_when(v1_seguro == "No" ~ "Ninguno", v481g_lab %in% v1_yes ~ "SIS"),
    v1_otro = case_when(
      v481d_lab %in% v1_yes | v481e_lab %in% v1_yes | v481f_lab %in% v1_yes |
        v481h_lab %in% v1_yes | v481x_lab %in% v1_yes ~ "Otro",
      v481d_lab == "No" & v481e_lab == "No" & v481f_lab == "No" & v481h_lab == "No" &
        v481x_lab == "No" ~ "Ningun otro"),
    v1_tto = case_when(v1_sis == "SIS" & v1_otro == "Ningun otro" ~ "Solo SIS",
                       v1_sis == "Ninguno" & v1_otro == "Ningun otro" ~ "Ninguno"),
    v1_etnia = case_when(v131_lab %in% c("CASTELLANO", "Spanish speaker") ~ "Castellano",
                         v131_lab == "Foreign language" ~ "Extranjero",
                         v131_lab %in% c("Quechua", "QUECHUA") ~ "Quechua",
                         is.na(v131_lab) ~ NA_character_,
                         TRUE ~ "Aymara/Otras"))

steps_v1 <- list(
  "1 Births in the 5 years before the interview (REC41)" = function(d) d,
  "2 v1: drop missing weight (drop_na(wgdn))" = function(d) filter(d, !is.na(v005)),
  "3 v1: SIS only or no insurance (drop_na(seguro_tto))" = function(d) filter(d, !is.na(v1_tto)),
  "4 v1: last birth (midx == 1)" = function(d) filter(d, midx == 1),
  "5 v1: completed interview (label 'Completed'/'Completa')" = function(d) filter(d, v015_lab %in% c("Completed", "Completa")),
  "6 v1: edadg != '12-14' (missing age-group label also dropped)" = function(d) filter(d, !is.na(v1_edadg), v1_edadg != "12-14"),
  "7 v1: etnia != 'Extranjero' (missing mother tongue also dropped)" = function(d) filter(d, !is.na(v1_etnia), v1_etnia != "Extranjero")
)
flow_v1 <- run_flow(births_v1, steps_v1, "v1 replication")

flow <- bind_rows(flow_v2, flow_v1)
write_csv(flow, file.path(RES_DIR, "flow.csv"))

n_v1 <- flow_v1 %>% filter(step_no == max(step_no), year == "Total") %>% pull(n)
message("v1 flow replication: n = ", n_v1, " (target 95644)")

# ---- 5. Save ----------------------------------------------------------------------------
saveRDS(births, file.path(DATA_DIR, "births_all.rds"))
saveRDS(sample_v2_all, file.path(DATA_DIR, "sample_v2_before_cc.rds"))
saveRDS(reduce(steps_v1, function(d, f) f(d), .init = births_v1), file.path(DATA_DIR, "sample_v1_replication.rds"))
