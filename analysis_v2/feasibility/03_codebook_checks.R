# Feasibility — coding checks by year (2009-2024) for the exposure (V481, V481D-X, V481G = SIS)
# and mother tongue (V131): SPSS variable and value labels read from each year's .SAV, plus the
# page of the INEI data dictionary (PDF inside the module 70 / 1634 zip, copied to
# boveda/datos/inei_zips) where V481D-V481X are listed (located with pdftotext; 2016-2022 dictionaries
# are in boveda/datos/raw/<year>/ and were checked for v2).
source(here::here("analysis_v2", "R", "00_setup.R"))
FEAS_RAW <- file.path(DATA_DIR, "feasibility_raw")
OUT <- file.path(RES_DIR, "feasibility")

dict_pages <- tribble(
  ~year, ~dictionary_file, ~pages_v481,
  2009, "238-Modulo70.zip: Diccionario2009.pdf", "138-139 (definition), 149 (codes 0 No / 1 Yes)",
  2010, "260-Modulo70.zip: Diccionario ENDES 2010.pdf", "72-73",
  2011, "290-Modulo70.zip: Diccionario2011.pdf", "74",
  2012, "323-Modulo70.zip: Diccionario 2012.pdf", "87",
  2013, "407-Modulo70.zip: Diccionario.pdf", "69-70",
  2014, "441-Modulo70.zip: Diccionario Individual.pdf", "52",
  2015, "504-Modulo70.zip: DICCIONARIO DE DATOS MUJER 2015.pdf", "47",
  2023, "910-Modulo1634.zip: Diccionario - REC42.pdf", "7",
  2024, "968-Modulo1634.zip: Diccionario - REC42.pdf", "7-8")

lab_of <- function(y, v) {
  dir <- if (y %in% 2016:2022) here("boveda", "datos", "raw", y) else file.path(FEAS_RAW, y)
  f <- list.files(dir, pattern = "^REC42[.]sav$", ignore.case = TRUE, full.names = TRUE)
  d <- read_sav(f, n_max = 1); names(d) <- tolower(names(d))
  if (!v %in% names(d)) return(NA_character_)
  attr(d[[v]], "label")
}
tongue_labels <- function(y) {
  dir <- if (y %in% 2016:2022) here("boveda", "datos", "raw", y) else file.path(FEAS_RAW, y)
  f <- list.files(dir, pattern = "^REC0111[.]sav$", ignore.case = TRUE, full.names = TRUE)
  d <- read_sav(f, n_max = 1); names(d) <- tolower(names(d))
  l <- attr(d$v131, "labels"); paste(paste0(l, "=", names(l)), collapse = "; ")
}

chk <- map_dfr(2009:2024, function(y) {
  tibble(year = y,
         v481g_label = lab_of(y, "v481g"), v481d_label = lab_of(y, "v481d"), v481e_label = lab_of(y, "v481e"),
         v481f_label = lab_of(y, "v481f"), v481h_label = lab_of(y, "v481h"), v481x_label = lab_of(y, "v481x"),
         v131_value_labels = tongue_labels(y))
}) %>% left_join(dict_pages, by = "year")
write_csv(chk, file.path(OUT, "codebook_checks.csv"))
print(chk %>% select(year, v481g_label, v481h_label), n = 20, width = 200)
