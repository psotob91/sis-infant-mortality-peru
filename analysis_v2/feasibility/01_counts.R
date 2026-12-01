# Feasibility of extending the ENDES years — counts by year, 2009-2024 (input for the precision
# projection). Same selection as analysis v2 up to the exposure: last live birth (midx = 1), child
# aged 12 completed months or less at the interview, completed interview, mother aged 15+, mother
# tongue not foreign (missing kept), mother with SIS only or no health insurance.
# Sources: 2016-2022 boveda/datos/raw (= INEI zips); 2009-2015 and 2023-2024 the INEI zips copied
# to boveda/datos/inei_zips and extracted by 00_copy_extract.R. Nothing about effects is computed.
source(here::here("analysis_v2", "R", "00_setup.R"))

FEAS_RAW <- file.path(DATA_DIR, "feasibility_raw")
OUT <- file.path(RES_DIR, "feasibility"); dir.create(OUT, showWarnings = FALSE)

read_mod <- function(y, module, vars) {
  RAW_DIR <<- if (y %in% 2016:2022) here("boveda", "datos", "raw") else FEAS_RAW
  read_endes(y, module, vars)
}

# mother tongue: 2009-2016 1 Spanish, 2 Quechua, 3 Aymara, 4 other native, 5 foreign;
# 2017-2024 1 Quechua, 2 Aymara, 3-9 other native, 10 Spanish, 11-12 foreign (SPSS value labels,
# checked year by year in 03_codebook_checks.R)
foreign <- function(year, code) ifelse(year <= 2016, code == 5, code %in% 11:12)

one_year <- function(y) {
  w <- read_mod(y, "REC0111", c("caseid", "v005", "v008", "v012", "v015", "v021", "v131", "v024", "v025"))
  b <- read_mod(y, "REC21", c("caseid", "bidx", "b3", "b5", "b7"))
  m <- read_mod(y, "REC41", c("caseid", "midx"))
  i <- read_mod(y, "REC42", c("caseid", "v481", "v481d", "v481e", "v481f", "v481g", "v481h", "v481x"))
  d <- m %>% filter(num(midx) == 1) %>%
    left_join(b, by = c("caseid", "midx" = "bidx", "year")) %>%
    left_join(w, by = c("caseid", "year")) %>% left_join(i, by = c("caseid", "year")) %>%
    mutate(across(-c(caseid), num))
  yes <- function(x) !is.na(x) & x == 1
  d %>% mutate(
    age_m = v008 - b3,
    other = yes(v481d) | yes(v481e) | yes(v481f) | yes(v481h) | yes(v481x),
    no_other = !is.na(v481d) & !is.na(v481e) & !is.na(v481f) & !is.na(v481h) & !is.na(v481x) & !other,
    tto = case_when(v481 == 0 & no_other ~ 0, v481 == 1 & yes(v481g) & no_other ~ 1),
    neo = b5 == 0 & !is.na(b7) & b7 == 0,
    d12 = b5 == 0 & !is.na(b7) & b7 <= 11,
    w = v005 / 1e6) %>%
    filter(!is.na(age_m), age_m <= 12, v015 == 1, v012 >= 15,
           is.na(v131) | !foreign(year, v131), !is.na(tto), !is.na(w))
}

all <- map_dfr(2009:2024, one_year)
saveRDS(all, file.path(DATA_DIR, "feasibility_children.rds"))

counts <- all %>% group_by(year) %>%
  summarise(children = n(),
            n_sis = sum(tto == 1), n_none = sum(tto == 0),
            pct_sis_weighted = round(100 * sum(w[tto == 1]) / sum(w), 1),
            neo_sis = sum(neo & tto == 1), neo_none = sum(neo & tto == 0),
            d12_sis = sum(d12 & tto == 1), d12_none = sum(d12 & tto == 0),
            neo_rate_sis_w = round(1000 * sum(w * neo * (tto == 1)) / sum(w * (tto == 1)), 2),
            neo_rate_none_w = round(1000 * sum(w * neo * (tto == 0)) / sum(w * (tto == 0)), 2),
            d12_rate_sis_w = round(1000 * sum(w * d12 * (tto == 1)) / sum(w * (tto == 1)), 2),
            d12_rate_none_w = round(1000 * sum(w * d12 * (tto == 0)) / sum(w * (tto == 0)), 2),
            psu = n_distinct(v021)) %>%
  mutate(year = as.character(year))
counts <- bind_rows(counts, counts %>% summarise(year = "Total 2009-2024",
  across(c(children, n_sis, n_none, neo_sis, neo_none, d12_sis, d12_none, psu), sum)))
write_csv(counts, file.path(OUT, "counts_by_year.csv"))
print(counts, n = 30, width = 200)
