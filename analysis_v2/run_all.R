# analysis_v2 — run the whole corrected pipeline with one command, from the repository root:
#
#   Rscript analysis_v2/run_all.R
#
# Environment variables (optional):
#   ENDES_RAW  folder with the ENDES .SAV files, one sub-folder per year (default: boveda/datos/raw)
#   B_REPS     bootstrap replicates (default 1000; per imputation in 06_mi.R)
#   MI_M       number of imputations (06_mi.R, primary analysis)
#   N_CORES    parallel workers (default: cores - 1)
# 06_mi.R also has MI_STAGE = "pilot" (fraction of missing information) and "pool" (re-pool saved
# replicates); they are not part of the standard run.
#
# Each step runs in a fresh R session so that no object leaks from one step to the next.

steps <- list(
  list(s = "analysis_v2/R/01_build_data.R"),      # analytic file, selection flow, v1 flow replication
  list(s = "analysis_v2/R/02_missing.R"),         # missing PS covariates (reported before any effect)
  list(s = "analysis_v2/R/validate_mest.R"),      # M-estimation code vs glm_weightit (simulated outcomes)
  list(s = "analysis_v2/R/03_estimate.R"),        # complete cases (sensitivity)
  list(s = "analysis_v2/R/06_mi.R", env = c(MI_STAGE = "main")),   # PRIMARY: MI x design bootstrap
  list(s = "analysis_v2/R/06_mi.R", env = c(MI_STAGE = "preDU")),  # sensitivity: before DU 017-2019
  list(s = "analysis_v2/R/04_tables_figures.R"),  # results_v2/*.csv, analysis_v2/figures/*.png
  list(s = "analysis_v2/R/05_decomposition.R"),   # v1 -> v2, one correction at a time
  list(s = "analysis_v2/R/07_figures_journal.R")  # journal figures (forest, risks, balance, flow) + CSV
)
reports <- c("analysis_v2/supplement_methods.qmd", "analysis_v2/report_v1_vs_v2.qmd")

rscript <- file.path(R.home("bin"), "Rscript")
for (st in steps) {
  label <- paste(st$s, if (!is.null(st$env)) paste(names(st$env), st$env, sep = "=", collapse = " "))
  message("\n=== ", label, " ===")
  t0 <- Sys.time()
  if (!is.null(st$env)) do.call(Sys.setenv, as.list(st$env))
  status <- system2(rscript, st$s)
  if (!is.null(st$env)) Sys.unsetenv(names(st$env))
  if (status != 0) stop("Step failed: ", label)
  message("    done in ", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), " min")
}
for (r in reports) {
  message("\n=== render ", r, " ===")
  status <- system2("quarto", c("render", r))
  if (status != 0) stop("Render failed: ", r)
}
message("\nPipeline v2 finished.")
