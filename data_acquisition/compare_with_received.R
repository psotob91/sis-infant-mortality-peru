#!/usr/bin/env Rscript
# -----------------------------------------------------------------------------
# compare_with_received.R
#
# Read-only comparison between the .SAV files rebuilt from INEI
# (<extract_dir>/<year>/<MODULE>.SAV) and the .SAV files originally received by
# the investigators (<received_dir>/<year>/<MODULE>.SAV, any case).
# For each year x module: sha256 identical? If not: rows, columns, variable
# names, variable labels, value labels, and number of cells that differ
# (after sorting by the module's key variables).
#
# Usage (from the repository root):
#   Rscript data_acquisition/compare_with_received.R \
#     --extract-dir boveda/datos_inei_extraido --received-dir boveda/datos/raw \
#     --out boveda/datos_inei_comparacion.csv
# -----------------------------------------------------------------------------
suppressPackageStartupMessages({ library(haven); library(openssl) })

args <- commandArgs(trailingOnly = TRUE)
get_arg <- function(flag, default) { i <- match(flag, args); if (is.na(i)) default else args[[i + 1]] }
extract_dir  <- get_arg("--extract-dir", "boveda/datos_inei_extraido")
received_dir <- get_arg("--received-dir", "boveda/datos/raw")
out_csv      <- get_arg("--out", "boveda/datos_inei_comparacion.csv")
years_arg    <- get_arg("--years", NULL)

sha256_file <- function(path) { con <- file(path, "rb"); on.exit(close(con))
  paste(as.character(openssl::sha256(con)), collapse = "") }

keys <- list(RECH0 = "HHID", RECH1 = c("HHID", "HVIDX"), RECH4 = c("HHID", "IDXH4"),
             REC0111 = "CASEID", REC91 = "CASEID", REC21 = c("CASEID", "BIDX"),
             REC41 = c("CASEID", "MIDX"), REC42 = "CASEID", RE516171 = "CASEID")

find_received <- function(year, module) {
  f <- list.files(file.path(received_dir, year), full.names = TRUE)   # top level only
  f[toupper(basename(f)) == paste0(module, ".SAV")]
}

lab_of <- function(x) { l <- attr(x, "label", exact = TRUE); if (is.null(l)) "" else l }
vlab_of <- function(x) { l <- attr(x, "labels", exact = TRUE)
  if (is.null(l)) "" else paste(names(l), unname(l), sep = "=", collapse = "|") }

rows <- list()
for (yd in sort(list.dirs(extract_dir, recursive = FALSE))) {
  year <- basename(yd)
  if (!is.null(years_arg) && !(year %in% strsplit(years_arg, ",")[[1]])) next
  for (f in sort(list.files(yd, pattern = "\\.SAV$", full.names = TRUE))) {
    module <- sub("\\.SAV$", "", basename(f))
    r <- find_received(year, module)
    res <- list(year = year, module = module, inei_sha256 = sha256_file(f),
                received_file = if (length(r)) r[1] else NA_character_,
                received_sha256 = NA, sha256_identical = NA,
                rows_inei = NA, rows_received = NA, cols_inei = NA, cols_received = NA,
                vars_only_inei = NA, vars_only_received = NA,
                var_labels_differ = NA, value_labels_differ = NA,
                type_differ = NA, key_unique = NA, cells_differ = NA, vars_with_diff = NA)
    if (length(r) == 0) { rows[[length(rows) + 1]] <- as.data.frame(res); next }
    res$received_sha256 <- sha256_file(r[1])
    res$sha256_identical <- res$received_sha256 == res$inei_sha256
    a <- read_sav(f, user_na = TRUE); b <- read_sav(r[1], user_na = TRUE)
    names(a) <- toupper(names(a)); names(b) <- toupper(names(b))
    res$rows_inei <- nrow(a); res$rows_received <- nrow(b)
    res$cols_inei <- ncol(a); res$cols_received <- ncol(b)
    oi <- setdiff(names(a), names(b)); orc <- setdiff(names(b), names(a))
    res$vars_only_inei <- paste(oi, collapse = ";"); res$vars_only_received <- paste(orc, collapse = ";")
    common <- intersect(names(a), names(b))
    res$var_labels_differ <- paste(common[vapply(common, function(v) lab_of(a[[v]]) != lab_of(b[[v]]), TRUE)], collapse = ";")
    res$value_labels_differ <- paste(common[vapply(common, function(v) vlab_of(a[[v]]) != vlab_of(b[[v]]), TRUE)], collapse = ";")
    res$type_differ <- paste(common[vapply(common, function(v) class(zap_labels(a[[v]]))[1] != class(zap_labels(b[[v]]))[1], TRUE)], collapse = ";")
    k <- intersect(keys[[module]], common)
    if (length(k) && nrow(a) == nrow(b)) {
      ka <- do.call(paste, c(lapply(k, function(v) trimws(as.character(zap_labels(a[[v]])))), sep = "|"))
      kb <- do.call(paste, c(lapply(k, function(v) trimws(as.character(zap_labels(b[[v]])))), sep = "|"))
      res$key_unique <- !anyDuplicated(ka) && !anyDuplicated(kb)
      if (res$key_unique && setequal(ka, kb)) {
        a <- a[order(ka), ]; b <- b[match(sort(ka), kb), ]
        nd <- vapply(common, function(v) {
          x <- zap_labels(a[[v]]); y <- zap_labels(b[[v]])
          if (is.character(x) || is.character(y)) { x <- trimws(as.character(x)); y <- trimws(as.character(y)) }
          sum(!((is.na(x) & is.na(y)) | (!is.na(x) & !is.na(y) & x == y)))
        }, 0)
        res$cells_differ <- sum(nd)
        res$vars_with_diff <- paste(sprintf("%s(%d)", names(nd)[nd > 0], nd[nd > 0]), collapse = ";")
      } else if (res$key_unique) res$vars_with_diff <- "key sets differ"
    }
    rows[[length(rows) + 1]] <- as.data.frame(res)
    cat(sprintf("%s %-9s sha_identical=%s rows %s/%s cols %s/%s cells_differ=%s\n", year, module,
                res$sha256_identical, res$rows_inei, res$rows_received, res$cols_inei,
                res$cols_received, res$cells_differ))
  }
}
out <- do.call(rbind, rows)
utils::write.csv(out, out_csv, row.names = FALSE)
cat("Written", out_csv, "\n")
