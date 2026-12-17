#!/usr/bin/env Rscript
# Build data/raw/<round>/<MODULE>.SAV from the zip files published by INEI, checked by SHA-256.
# From the repository root:
#
#   Rscript data_acquisition/get_endes.R --download         # fetch from INEI the zip files that are missing
#   Rscript data_acquisition/get_endes.R --zips C:/my/zips  # use zip files already on disk (found by name)
#
# Options: --out DIR (default data/raw), --zips DIR (default data/zips), --rounds 2010,2011.
# A .SAV file that is already in place with the right SHA-256 is not touched. The script stops when a
# file differs from endes_files.csv: INEI sometimes republishes its files.

args <- commandArgs(trailingOnly = TRUE)
option <- function(flag, default) { i <- match(flag, args); if (is.na(i)) default else args[[i + 1]] }
download <- "--download" %in% args
zips <- option("--zips", file.path("data", "zips"))
out_dir <- option("--out", Sys.getenv("SIS_RAW", file.path("data", "raw")))
inventory <- file.path("data_acquisition", "endes_files.csv")
if (!file.exists(inventory)) stop("Run this script from the repository root")
files <- utils::read.csv(inventory, colClasses = "character")
rounds <- option("--rounds", NULL)
if (!is.null(rounds)) files <- files[files$year %in% strsplit(rounds, ",")[[1]], ]

sha256 <- function(path) {
  con <- file(path, "rb"); on.exit(close(con))
  paste(as.character(openssl::sha256(con)), collapse = "")
}
on_disk <- list.files(zips, pattern = "\\.zip$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE)

get_zip <- function(r) {
  hit <- on_disk[tolower(basename(on_disk)) == tolower(r$zip_file)]
  target <- file.path(zips, r$zip_file)
  if (length(hit)) return(hit)
  if (file.exists(target)) return(target)
  if (!download) stop(r$zip_file, " is not in ", zips, "; add --download to fetch it from INEI")
  dir.create(zips, recursive = TRUE, showWarnings = FALSE)
  message("downloading ", r$url)
  h <- curl::new_handle(connecttimeout = 60, timeout = 1800, failonerror = TRUE)
  part <- paste0(target, ".part")
  curl::curl_download(r$url, part, handle = h)
  file.rename(part, target)
  Sys.sleep(5)                                   # the server limits bursts of requests
  target
}

checked <- character()
for (i in seq_len(nrow(files))) {
  r <- files[i, ]
  out <- file.path(out_dir, r$year, paste0(r$sav, ".SAV"))
  if (file.exists(out) && sha256(out) == r$sav_sha256) next
  zip <- get_zip(r)
  zip <- zip[vapply(zip, function(z) z %in% checked || sha256(z) == r$zip_sha256, NA)]
  if (!length(zip)) stop("The SHA-256 of ", r$zip_file, " differs from the inventory")
  zip <- zip[1]; checked <- union(checked, zip)
  # names inside the zip: <MODULE>.SAV; <MODULE>_<round>.sav since 2023; REC516171.SAV in 2010. Some
  # names are not valid UTF-8 and are compared as ASCII.
  members <- utils::unzip(zip, list = TRUE)$Name
  name <- iconv(basename(members), from = "latin1", to = "ASCII", sub = "?")
  stem <- toupper(sub("[.]sav$", "", name, ignore.case = TRUE))
  m <- members[grepl("[.]sav$", name, ignore.case = TRUE) &
                 (stem %in% c(r$sav, paste0(r$sav, "_", r$year)) | (r$sav == "RE516171" & stem == "REC516171"))]
  if (length(m) != 1) stop("Expected one ", r$sav, ".SAV in ", zip, ", found ", length(m))
  tmp <- tempfile("endes"); dir.create(tmp)
  utils::unzip(zip, files = m, exdir = tmp, junkpaths = TRUE)
  f <- file.path(tmp, basename(m))
  if (sha256(f) != r$sav_sha256) stop(r$year, "/", r$sav, ".SAV differs from the inventory")
  dir.create(dirname(out), recursive = TRUE, showWarnings = FALSE)
  file.copy(f, out, overwrite = TRUE); unlink(tmp, recursive = TRUE)
  message(r$year, " ", r$sav, ": extracted and verified")
}
message(nrow(files), " files ready in ", normalizePath(out_dir, winslash = "/"))
