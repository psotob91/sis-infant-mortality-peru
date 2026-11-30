# extract_results.R
# ---------------------------------------------------------------------------
# Reads the result tables that the original analysis already wrote to
# Tables/*.docx and saves them as plain CSV files in results/, so that the
# Quarto manuscript can pull the numbers programmatically.
#
# This script does NOT re-run or modify the analysis. It only transcribes the
# cells of existing output tables, verbatim (as text). When the analysis is
# re-run and Tables/*.docx change, re-run this script and re-render the paper.
#
# Usage (from the repository root):
#   Rscript R/extract_results.R
# ---------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(officer)
})

tables <- c(
  table1           = "Tables/Tabla1.docx",
  table2_effects   = "Tables/Tabla_Effectos_Principal.docx",
  tableS1_effects  = "Tables/Tabla_Effectos_Sup1.docx",
  crude_outcomes   = "Tables/Tabla_outcomes_crudos.docx"
)

dir.create("results", showWarnings = FALSE)

docx_table_to_df <- function(path) {
  s <- officer::docx_summary(officer::read_docx(path))
  # each document written by gt::gtsave() holds a single table
  cells <- s[s$content_type == "table cell", c("row_id", "cell_id", "text")]
  n_row <- max(cells$row_id)
  n_col <- max(cells$cell_id)
  m <- matrix(NA_character_, nrow = n_row, ncol = n_col)
  for (i in seq_len(nrow(cells))) {
    m[cells$row_id[i], cells$cell_id[i]] <- trimws(cells$text[i])
  }
  df <- as.data.frame(m[-1, , drop = FALSE], stringsAsFactors = FALSE)
  hdr <- m[1, ]
  hdr[is.na(hdr) | hdr == ""] <- paste0("V", which(is.na(hdr) | hdr == ""))
  names(df) <- make.unique(hdr)
  df
}

for (nm in names(tables)) {
  df <- docx_table_to_df(tables[[nm]])
  out <- file.path("results", paste0(nm, ".csv"))
  utils::write.csv(df, out, row.names = FALSE, na = "", fileEncoding = "UTF-8")
  message("wrote ", out, " (", nrow(df), " rows x ", ncol(df), " cols)")
}
