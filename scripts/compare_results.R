# Compare two folders of results (CSV files), number by number:
#
#   Rscript scripts/compare_results.R <folder A> <folder B> [tolerance]     # default tolerance 1e-6
#
# For instance, run the pipeline with SIS_OUT=my_run and compare my_run/results with results.
args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 2) stop("Usage: Rscript scripts/compare_results.R <folder A> <folder B> [tolerance]")
tol <- if (length(args) > 2) as.numeric(args[3]) else 1e-6
skip <- "software_versions.csv"                                  # depends on the computer
files <- lapply(args[1:2], function(d) setdiff(list.files(d, pattern = "\\.csv$"), skip))
only <- c(setdiff(files[[1]], files[[2]]), setdiff(files[[2]], files[[1]]))
if (length(only)) message("Only in one folder: ", paste(only, collapse = ", "))
bad <- 0
for (f in intersect(files[[1]], files[[2]])) {
  r <- lapply(args[1:2], function(d) as.data.frame(readr::read_csv(file.path(d, f), show_col_types = FALSE, progress = FALSE)))
  eq <- all.equal(r[[1]], r[[2]], tolerance = tol, check.attributes = FALSE)
  if (!isTRUE(eq) || !identical(names(r[[1]]), names(r[[2]]))) { bad <- bad + 1; message(f, ": ", paste(eq, collapse = "; ")) }
}
message(length(intersect(files[[1]], files[[2]])), " files compared, ", bad, " with differences above ", tol)
if (bad || length(only)) quit(status = 1)
