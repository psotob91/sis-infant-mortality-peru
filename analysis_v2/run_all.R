# analysis_v2 — run the whole corrected pipeline with one command, from the repository root:
#
#   Rscript analysis_v2/run_all.R
#
# Environment variables (optional):
#   ENDES_RAW  folder with the ENDES .SAV files, one sub-folder per year (default: boveda/datos/raw)
#   B_REPS     bootstrap replicates (default 1000; per imputation in 06_mi.R)
#   MI_M       number of imputations (06_mi.R, primary analysis)
#   MI_STAGE   "main" (default) or "pilot" (fraction of missing information, von Hippel rule)
#   N_CORES    parallel workers (default: cores - 1)
#
# Each step runs in a fresh R session so that no object leaks from one step to the next.

steps <- c(
  "analysis_v2/R/01_build_data.R",     # analytic file, selection flow, v1 flow replication
  "analysis_v2/R/02_missing.R",        # missing PS covariates (F2-02 figure; F2-09 complete cases)
  "analysis_v2/R/validate_mest.R",     # M-estimation code vs glm_weightit (simulated outcomes)
  "analysis_v2/R/03_estimate.R",       # complete cases (sensitivity): PS, IPW pooled logistic, bootstrap
  "analysis_v2/R/06_mi.R",             # PRIMARY: multiple imputation x design bootstrap, Rubin's rules
  "analysis_v2/R/04_tables_figures.R", # results_v2/*.csv, analysis_v2/figures/*.png
  "analysis_v2/R/05_decomposition.R"   # v1 -> v2, one correction at a time
)
reports <- c("analysis_v2/supplement_methods.qmd", "analysis_v2/report_v1_vs_v2.qmd")

rscript <- file.path(R.home("bin"), "Rscript")
for (s in steps) {
  message("\n=== ", s, " ===")
  t0 <- Sys.time()
  status <- system2(rscript, s)
  if (status != 0) stop("Step failed: ", s)
  message("    done in ", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), " min")
}
for (r in reports) {
  message("\n=== render ", r, " ===")
  status <- system2("quarto", c("render", r))
  if (status != 0) stop("Render failed: ", r)
}
message("\nPipeline v2 finished.")
