# Study constants and run settings.

# ---- Study constants --------------------------------------------------------------------
YEARS <- 2010:2024                      # rounds of the ENDES that ask about SIS during pregnancy (S413)
WINDOWS <- c(12, 23, 35)                # age of the last live birth at the interview, completed months
K <- 12                                 # months of follow-up
SEED <- 20261130
BOOT_CHUNK <- 50                        # bootstrap replicates per cached batch

# Sets of survey rounds: all (primary) and SIS eligibility regimes.
#   2010-2014  SIS targeted by household poverty
#   2015-2024  direct enrolment of pregnant women without other insurance
#   2015-2019  the same, before the universal affiliation of Emergency Decree 017-2019
SUBSETS <- list("2010-2024" = 2010:2024, "2010-2014" = 2010:2014, "2015-2024" = 2015:2024,
                "2015-2019" = 2015:2019)
SUBSET_LAB <- c("2010-2024" = "Rounds 2010-2024 (primary)",
                "2010-2014" = "Rounds 2010-2014 (SIS targeted by household poverty)",
                "2015-2024" = "Rounds 2015-2024 (direct enrolment of pregnant women)",
                "2015-2019" = "Rounds 2015-2019 (before DU 017-2019)")

# Covariates of the propensity score and its model (restricted cubic splines for the continuous ones).
PS_COVS <- c("age", "region", "urban", "educ", "working", "tongue", "wealth_rank",
             "marital", "year", "multiple", "parity_cat", "male")
PS_FORMULA <- tto ~ rcs(age, 5) + region + urban + educ + working + tongue + rcs(wealth_rank, 5) +
  marital + year + multiple + parity_cat + male

# ENDES modules read (file name of the .SAV).
MODULES <- c("REC0111", "REC21", "REC41", "REC42", "RE516171", "REC94")

# Packages attached in the pipeline and packages whose version defines the estimates.
PIPELINE_PACKAGES <- c("haven", "dplyr", "tidyr", "readr", "purrr", "stringr", "tibble",
                       "WeightIt", "rms", "ggplot2")
ENGINE_PACKAGES <- c("WeightIt", "rms", "survey", "surveybootstrap", "cobalt")

# ---- Run settings (environment variables) -------------------------------------------------
#   SIS_RAW        folder with the .SAV files, one sub-folder per round    (default data/raw)
#   SIS_OUT        folder that receives results/ and figures/              (default the repository)
#   SIS_BOOTSTRAP  "run": draw the replicates (about 1.5 hours with 6 processes)
#                  "saved": use the replicates stored in results/replicates (minutes)   (default run)
#   SIS_REPLICATES folder with the stored replicates, for "saved"        (default results/replicates)
#   SIS_B_MAIN     replicates of the primary window                        (default 2000)
#   SIS_B_SENS     replicates of the windows of 23 and 35 months           (default 1000)
#   SIS_WORKERS    parallel R processes                                    (default cores - 1)
#   SIS_VERIFY     "no" skips the SHA-256 check of the .SAV files (only for synthetic data)
run_settings <- function() {
  env <- function(x, default) { v <- Sys.getenv(x); if (nzchar(v)) v else default }
  s <- list(raw_dir = env("SIS_RAW", file.path("data", "raw")),
            out_dir = env("SIS_OUT", "."),
            bootstrap = env("SIS_BOOTSTRAP", "run"),
            replicates = env("SIS_REPLICATES", file.path("results", "replicates")),
            B_main = as.integer(env("SIS_B_MAIN", "2000")),
            B_sens = as.integer(env("SIS_B_SENS", "1000")),
            workers = as.integer(env("SIS_WORKERS", max(1, parallel::detectCores() - 1))),
            verify = env("SIS_VERIFY", "yes") != "no")
  stopifnot(s$bootstrap %in% c("run", "saved"), s$B_main >= 2, s$B_sens >= 2, s$workers >= 1)
  s
}

# Versions of R and of the packages that determine the estimates. The estimation targets depend on
# this value, so that they run again when one of these versions changes, and only then.
engine_versions <- function() {
  c(R = as.character(getRversion()),
    vapply(ENGINE_PACKAGES, function(p) as.character(utils::packageVersion(p)), ""))
}

# Versions of every package recorded in renv.lock that is installed in this library.
software_versions <- function(lockfile = "renv.lock") {
  pk <- names(jsonlite::read_json(lockfile)$Packages)
  ip <- utils::installed.packages()[, "Version"]
  pk <- sort(intersect(pk, names(ip)))
  tibble::tibble(software = c("R", pk), version = c(as.character(getRversion()), unname(ip[pk])))
}
