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
          length(list.files("_test/figures", pattern = "\\.(pdf|tiff|png)$")) == 18)
for (f in list.files("_test/results", pattern = "\\.csv$")) {
  ref <- file.path("results", f)
  if (file.exists(ref)) stopifnot(ncol(read.csv(ref)) == ncol(read.csv(file.path("_test/results", f))))
}

# A second run repeats nothing except `engine`, which always checks the versions of the packages.
targets::tar_make(store = "_test/_targets")
second <- targets::tar_progress(store = "_test/_targets")
repeated <- setdiff(second$name[second$progress %in% c("completed", "dispatched", "errored")], "engine")
if (length(repeated)) stop("Steps repeated without changes: ", paste(repeated, collapse = ", "))

# With the stored replicates the results are the same.
drawn <- tools::md5sum(list.files("_test/results", pattern = "\\.csv$", full.names = TRUE))
Sys.setenv(SIS_BOOTSTRAP = "saved", SIS_REPLICATES = "_test/results/replicates")
targets::tar_make(store = "_test/_targets")
stopifnot(identical(drawn, tools::md5sum(names(drawn))))

message("Pipeline test passed: ", length(made), " result files")
