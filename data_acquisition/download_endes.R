#!/usr/bin/env Rscript
# -----------------------------------------------------------------------------
# build_endes_inputs.R  (file kept as download_endes.R)
#
# Rebuild the input microdata of the study (ENDES 2016-2022, SPSS .SAV files)
# from the original INEI zips, verified by sha256.
#
# Zip sources, in this order:
#   1. A local read-only copy of the INEI zips (`vault` in paths.local.yaml),
#      e.g. the pe-inei-vault of the unofficial-pe-inei-catalog project:
#      <vault>/<catalog_path>  (falls back to searching <vault> by file name).
#   2. Optionally (--download) the INEI portal URL in endes_files.csv, saved to
#      `download_dir` (never inside the vault).
#
# Every zip is checked against zip_sha256 in endes_files.csv; a mismatch stops
# the script (INEI may have republished the file). Rows with an empty zip_sha256
# are not pinned yet: the script reports the observed hash and continues only
# with --allow-unpinned.
#
# The .SAV files are extracted (flat, upper-case name) to
#   <work_dir>/<year>/<SAV>.SAV
# which is the layout Source/process_data_*.R expects (Data/Raw/<year>/...).
# Idempotent: a .SAV already present with the pinned sav_sha256 is not touched.
#
# Configuration: data_acquisition/paths.local.yaml (git-ignored), see
# paths.example.yaml. Command-line flags override it.
#
# Usage (from the repository root):
#   Rscript data_acquisition/download_endes.R
#   Rscript data_acquisition/download_endes.R --work-dir Data/Raw
#   Rscript data_acquisition/download_endes.R --download --allow-unpinned
#   Rscript data_acquisition/download_endes.R --pin-sav   # maintainers: record sav_sha256
# Requires: R >= 4.1; packages yaml, openssl, curl (curl only with --download).
# -----------------------------------------------------------------------------

suppressPackageStartupMessages({ library(openssl); library(yaml) })

args <- commandArgs(trailingOnly = TRUE)
get_arg <- function(flag, default = NULL) {
  i <- match(flag, args); if (is.na(i)) return(default)
  if (i == length(args)) stop("Missing value after ", flag); args[[i + 1]]
}
has_flag <- function(flag) flag %in% args

acq_dir <- "data_acquisition"
if (!file.exists(file.path(acq_dir, "endes_files.csv")))
  stop("Run from the repository root (data_acquisition/endes_files.csv not found).")
cfg_file <- get_arg("--config", file.path(acq_dir, "paths.local.yaml"))
cfg <- if (file.exists(cfg_file)) yaml::read_yaml(cfg_file) else list()

vault        <- get_arg("--vault", cfg$vault)
work_dir     <- get_arg("--work-dir", if (!is.null(cfg$work_dir)) cfg$work_dir else
                          file.path(tempdir(), "endes_inputs"))
download_dir <- get_arg("--download-dir", if (!is.null(cfg$download_dir)) cfg$download_dir else
                          file.path(tempdir(), "endes_zips"))
do_download  <- has_flag("--download")
allow_unpin  <- has_flag("--allow-unpinned")
pin_sav      <- has_flag("--pin-sav")
years        <- get_arg("--years", NULL)

norm <- function(p) normalizePath(p, winslash = "/", mustWork = FALSE)
if (!is.null(vault)) {
  vault <- norm(vault)
  for (d in c(work_dir, download_dir))
    if (startsWith(norm(d), paste0(vault, "/")) || norm(d) == vault)
      stop("work_dir/download_dir must be outside the vault (read-only): ", d)
}

files <- utils::read.csv(file.path(acq_dir, "endes_files.csv"), colClasses = "character")
sel <- if (is.null(years)) seq_len(nrow(files)) else which(files$year %in% strsplit(years, ",")[[1]])

sha256_file <- function(path) { con <- file(path, "rb"); on.exit(close(con))
  paste(as.character(openssl::sha256(con)), collapse = "") }

locate_zip <- function(r) {
  if (!is.null(vault)) {
    p <- file.path(vault, r$catalog_path)
    if (nzchar(r$catalog_path) && file.exists(p)) return(p)
    hit <- list.files(vault, pattern = paste0("^", r$zip_file, "$"), recursive = TRUE,
                      full.names = TRUE, ignore.case = TRUE)
    if (length(hit)) return(hit[1])
  }
  p <- file.path(download_dir, r$year, r$zip_file)
  if (file.exists(p)) return(p)
  if (!do_download) return(NA_character_)
  dir.create(dirname(p), recursive = TRUE, showWarnings = FALSE)
  message("   downloading ", r$url)
  h <- curl::new_handle(useragent = "endes-reproducibility-script (R curl)",
                        connecttimeout = 60, timeout = 1800, failonerror = TRUE)
  curl::curl_download(r$url, paste0(p, ".part"), handle = h, quiet = TRUE)
  if (!identical(readBin(paste0(p, ".part"), "raw", 2), as.raw(c(0x50, 0x4b)))) {
    unlink(paste0(p, ".part")); stop("Server did not return a zip: ", r$url)
  }
  file.rename(paste0(p, ".part"), p); Sys.sleep(5)
  p
}

zip_ok <- new.env()   # cache: zip path -> verified
report <- data.frame()
for (i in sel) {
  r <- files[i, ]
  out <- file.path(work_dir, r$year, paste0(r$sav, ".SAV"))
  if (file.exists(out) && nzchar(r$sav_sha256) && sha256_file(out) == r$sav_sha256) {
    cat(sprintf("[%s] %-9s present, sha256 OK\n", r$year, r$sav))
    report <- rbind(report, data.frame(year = r$year, sav = r$sav, status = "ok (present)"))
    next
  }
  z <- locate_zip(r)
  if (is.na(z)) {
    cat(sprintf("[%s] %-9s MISSING zip %s (not in vault; use --download)\n", r$year, r$sav, r$zip_file))
    report <- rbind(report, data.frame(year = r$year, sav = r$sav, status = "missing zip"))
    next
  }
  if (is.null(zip_ok[[z]])) {
    h <- sha256_file(z)
    if (!nzchar(r$zip_sha256)) {
      msg <- sprintf("%s is not pinned in endes_files.csv (observed sha256 %s)", r$zip_file, h)
      if (!allow_unpin) stop(msg, ". Rerun with --allow-unpinned to accept it.")
      warning(msg)
    } else if (h != r$zip_sha256) {
      stop(sprintf("sha256 mismatch for %s: expected %s, got %s (INEI may have republished it)",
                   z, r$zip_sha256, h))
    }
    zip_ok[[z]] <- TRUE
  }
  members <- utils::unzip(z, list = TRUE)$Name
  m <- members[toupper(basename(members)) == paste0(r$sav, ".SAV")]
  if (length(m) != 1) stop(sprintf("%s: expected one %s.SAV in %s, found %d", r$year, r$sav, z, length(m)))
  dir.create(dirname(out), recursive = TRUE, showWarnings = FALSE)
  tmpd <- tempfile("unz"); dir.create(tmpd)
  utils::unzip(z, files = m, exdir = tmpd, junkpaths = TRUE)   # reads the zip, never writes next to it
  file.copy(file.path(tmpd, basename(m)), out, overwrite = TRUE); unlink(tmpd, recursive = TRUE)
  hs <- sha256_file(out)
  if (nzchar(r$sav_sha256) && hs != r$sav_sha256 && !pin_sav)
    stop(sprintf("%s/%s.SAV sha256 %s differs from pinned %s", r$year, r$sav, hs, r$sav_sha256))
  if (pin_sav || !nzchar(r$sav_sha256)) files$sav_sha256[i] <- hs
  cat(sprintf("[%s] %-9s extracted from %s\n", r$year, r$sav, basename(z)))
  report <- rbind(report, data.frame(year = r$year, sav = r$sav, status = "ok (extracted)"))
}

if (pin_sav) {
  utils::write.csv(files, file.path(acq_dir, "endes_files.csv"), row.names = FALSE)
  cat("sav_sha256 written to endes_files.csv\n")
}
cat("\nSummary:\n"); print(table(report$status))
cat(".SAV files in", norm(work_dir), "\n")
if (any(report$status == "missing zip")) quit(status = 2)
