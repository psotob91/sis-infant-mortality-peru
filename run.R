# Run the analysis from the repository root:
#
#   Rscript run.R              # complete analysis, bootstrap included (about 1.5 hours with 6 processes)
#   Rscript run.R --saved      # the same, with the bootstrap replicates stored in results/replicates
#
# Only the steps whose inputs changed since the last run are executed. Other settings: R/config.R.
if ("--saved" %in% commandArgs(trailingOnly = TRUE)) Sys.setenv(SIS_BOOTSTRAP = "saved")
targets::tar_make()
