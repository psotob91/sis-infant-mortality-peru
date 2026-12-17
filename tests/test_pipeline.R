# Run the whole pipeline on synthetic data with a few bootstrap replicates, in _test/. Nothing in
# results/, figures/ or _targets/ is touched. From the repository root:
#
#   Rscript tests/test_pipeline.R

source("tests/synthetic_endes.R")
unlink("_test", recursive = TRUE); dir.create("_test")
make_synthetic_endes(file.path("_test", "raw"))
Sys.setenv(SIS_RAW = "_test/raw", SIS_OUT = "_test", SIS_VERIFY = "no", SIS_BOOTSTRAP = "run", SIS_B_MAIN = "12", SIS_B_SENS = "12")
if (!nzchar(Sys.getenv("SIS_WORKERS"))) Sys.setenv(SIS_WORKERS = "2")
targets::tar_make(store = "_test/_targets")

expected <- c(sub("\\.csv$", "", list.files("results", pattern = "\\.csv$")))
made <- sub("\\.csv$", "", list.files("_test/results", pattern = "\\.csv$"))
stopifnot(length(made) > 30, !length(setdiff(expected, made)),
          length(list.files("_test/figures", pattern = "\\.(pdf|tiff|png)$")) == 18,
          !length(targets::tar_outdated(store = "_test/_targets", callr_function = NULL)))
for (f in list.files("_test/results", pattern = "\\.csv$")) {
  ref <- file.path("results", f)
  if (file.exists(ref)) stopifnot(ncol(read.csv(ref)) == ncol(read.csv(file.path("_test/results", f))))
}
message("Pipeline test passed: ", length(made), " result files")
