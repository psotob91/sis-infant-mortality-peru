# analysis_v2 — data acquisition for the extended period (F2-22: 2009-2024). NOT run by
# run_all.R: it needs the read-only INEI catalog vault (C:/unofficial-pe-inei-catalog).
#
# For 2009-2015 and 2023-2024 (2016-2022 are already in boveda/datos/raw, F2-04): copies the
# original INEI zips of the modules used (REC0111, REC21, REC41, REC42, RE516171) from the catalog
# vault to boveda/datos/inei_zips/<year>/ (sha256 checked against the catalog manifest), extracts
# each .SAV to boveda/datos/raw/<year>/<MODULE>.SAV, and appends one manifest row per zip and per
# extracted .SAV to boveda/MANIFIESTO.csv. Nothing is downloaded; nothing is written in the catalog.
source(here::here("analysis_v2", "R", "00_setup.R"))
CAT <- Sys.getenv("INEI_CATALOG", unset = "C:/unofficial-pe-inei-catalog")
VAULT <- file.path(CAT, "pe-inei-vault")
man <- read_csv(file.path(CAT, "pe-inei-endes/manifests/data.csv"), show_col_types = FALSE,
                col_types = cols(.default = "c"))
# INEI module that contains each .SAV: 2009-2019 codes 66/67/69/70/71, 2020+ 1631/1632/1633/1634/1635
modmap <- tribble(~sav, ~old, ~new,
  "REC0111", "66", "1631", "REC21", "67", "1632", "REC41", "69", "1633",
  "REC42", "70", "1634", "RE516171", "71", "1635")
yrs <- c(2009:2015, 2023:2024)
need <- tidyr::crossing(year = as.character(yrs), modmap) %>%
  mutate(module_code = if_else(as.integer(year) >= 2020, new, old)) %>%
  # 2012: V191 in REC0111 is truncated (values below -99,999 stored as missing: the whole poorest
  # quintile) -> the household wealth score HV271 (RECH23, module 65) is used instead (01_build_data.R)
  bind_rows(tibble(year = "2012", sav = "RECH23", module_code = "65")) %>%
  left_join(man %>% select(year, module_code, url, vault_path, sha256), by = c("year", "module_code"))
if (anyNA(need$vault_path)) stop("Missing in the catalog: ", paste(need$year[is.na(need$vault_path)], need$sav[is.na(need$vault_path)], collapse = "; "))

sha <- function(f) paste0(as.character(openssl::sha256(file(f))))   # plain character, not class "hash"
rows <- list()
for (i in seq_len(nrow(need))) {
  r <- need[i, ]
  src <- file.path(VAULT, r$vault_path)
  zdst <- here("boveda", "datos", "inei_zips", r$year, basename(r$vault_path))
  dir.create(dirname(zdst), recursive = TRUE, showWarnings = FALSE)
  if (!file.exists(zdst)) file.copy(src, zdst)
  stopifnot(sha(src) == r$sha256, sha(zdst) == r$sha256)
  rows[[length(rows) + 1]] <- tibble(
    archivo = paste0("datos/inei_zips/", r$year, "/", basename(zdst)), bytes = as.character(file.size(zdst)),
    sha256 = r$sha256, origen = normalizePath(src), url = r$url, fecha_copia = format(Sys.Date()),
    aportado_por = "catalogo pe-inei-vault (usuario)", sha_origen_igual = "si")
  # zip::unzip copes with member names that are not valid UTF-8 (some 2012-2014 zips);
  # 2023+ names carry the year (REC0111_2023.sav)
  members <- zip::zip_list(zdst)$filename
  stem <- if (r$sav == "RE516171") "REC?516171" else r$sav      # 2010 names it REC516171.SAV
  m <- members[grepl(paste0("(^|/)", stem, "(_[0-9]{4})?[.]sav$"), members, ignore.case = TRUE)]
  if (length(m) != 1) stop("Not exactly one ", r$sav, " in ", zdst)
  tmp <- file.path(tempdir(), paste0("z", i)); dir.create(tmp, showWarnings = FALSE)
  zip::unzip(zdst, files = m, exdir = tmp)
  sdst <- here("boveda", "datos", "raw", r$year, paste0(r$sav, ".SAV"))
  dir.create(dirname(sdst), recursive = TRUE, showWarnings = FALSE)
  file.copy(file.path(tmp, m), sdst, overwrite = TRUE)
  unlink(tmp, recursive = TRUE)
  rows[[length(rows) + 1]] <- tibble(
    archivo = paste0("datos/raw/", r$year, "/", basename(sdst)), bytes = as.character(file.size(sdst)),
    sha256 = sha(sdst), origen = paste0(normalizePath(zdst), " :: ", m), url = r$url,
    fecha_copia = format(Sys.Date()), aportado_por = "extraido del zip INEI (claude)", sha_origen_igual = "si")
}
new <- bind_rows(rows)
mf <- here("boveda", "MANIFIESTO.csv")
old <- read_csv(mf, show_col_types = FALSE, col_types = cols(.default = "c"))
new <- new %>% filter(!archivo %in% old$archivo)
if (nrow(new)) cat(paste0(apply(new, 1, function(x) paste0('"', x, '"', collapse = ",")), "\n"),
                   file = mf, append = TRUE, sep = "")
message("files checked: ", nrow(need), " zips; manifest rows added: ", nrow(new))
