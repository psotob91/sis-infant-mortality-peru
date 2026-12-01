# Feasibility of extending the ENDES years (2009-2015, 2023-2024): copy the original INEI zips from
# the read-only catalog vault into the project vault (sha256 checked against the catalog manifest,
# rows appended to boveda/MANIFIESTO.csv), then extract REC0111, REC21, REC41, REC42 to a work
# folder outside git (analysis_v2/data/feasibility_raw/<year>/). 2016-2022 are read from
# boveda/datos/raw (byte-identical to the INEI zips). Nothing is downloaded.
source(here::here("analysis_v2", "R", "00_setup.R"))
CAT <- "C:/unofficial-pe-inei-catalog"
VAULT <- file.path(CAT, "pe-inei-vault")
mods <- read_csv(file.path(CAT, "pe-inei-endes/catalog/modules.csv"), show_col_types = FALSE,
                 col_types = cols(.default = "c"))
man <- read_csv(file.path(CAT, "pe-inei-endes/manifests/data.csv"), show_col_types = FALSE,
                col_types = cols(.default = "c"))
need <- mods %>% filter(toupper(file) %in% c("REC0111", "REC21", "REC41", "REC42"),
                        year %in% c(2009:2015, 2023:2024)) %>%
  distinct(year, module_code, file) %>%
  left_join(man %>% select(year, module_code, url, vault_path, bytes, sha256), by = c("year", "module_code"))
stopifnot(!anyNA(need$vault_path))
dest_root <- here("boveda", "datos", "inei_zips")
work <- file.path(DATA_DIR, "feasibility_raw")
sha <- function(f) as.character(openssl::sha256(file(f)))
rows <- list()
for (i in seq_len(nrow(need))) {
  r <- need[i, ]
  src <- file.path(VAULT, r$vault_path)
  dst <- file.path(dest_root, r$year, basename(r$vault_path))
  dir.create(dirname(dst), recursive = TRUE, showWarnings = FALSE)
  if (!file.exists(dst)) file.copy(src, dst)
  h_src <- sha(src); h_dst <- sha(dst)
  stopifnot(h_src == r$sha256, h_dst == r$sha256)
  rows[[i]] <- tibble(archivo = paste0("datos/inei_zips/", r$year, "/", basename(dst)),
                      bytes = file.size(dst), sha256 = h_dst, origen = normalizePath(src),
                      url = r$url, fecha_copia = format(Sys.Date()), aportado_por = "catalogo pe-inei-vault (usuario)",
                      sha_origen_igual = "si")
  # zip::unzip handles member names that are not valid UTF-8 (some 2012-2013 zips); only the
  # needed .SAV is extracted.
  tmp <- file.path(tempdir(), paste0("z", i)); dir.create(tmp)
  members <- zip::zip_list(dst)$filename
  m <- members[grepl(paste0("(^|/)", r$file, "(_[0-9]{4})?[.]sav$"), members, ignore.case = TRUE)]  # 2023+: REC0111_2023.sav
  stopifnot(length(m) == 1)
  zip::unzip(dst, files = m, exdir = tmp)
  sav <- file.path(tmp, m)
  dir.create(file.path(work, r$year), recursive = TRUE, showWarnings = FALSE)
  file.copy(sav, file.path(work, r$year, paste0(toupper(r$file), ".SAV")), overwrite = TRUE)
  unlink(tmp, recursive = TRUE)
}
new <- bind_rows(rows)
mf <- here("boveda", "MANIFIESTO.csv")
old <- read_csv(mf, show_col_types = FALSE, col_types = cols(.default = "c"))
new <- new %>% filter(!archivo %in% old$archivo)
if (nrow(new)) {
  lines <- apply(new, 1, function(x) paste0('"', x, '"', collapse = ","))
  cat(paste0(lines, "\n"), file = mf, append = TRUE, sep = "")
}
message("zips copied and verified: ", nrow(need), "; manifest rows added: ", nrow(new))
