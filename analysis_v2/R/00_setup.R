# analysis_v2 — common setup: packages, paths, seed, helpers.
# Run from anywhere inside the repository; paths are resolved with here().

suppressPackageStartupMessages({
  library(here)
  library(haven)
  library(dplyr)
  library(tidyr)
  library(readr)
  library(purrr)
  library(stringr)
})

options(dplyr.summarise.inform = FALSE, survey.lonely.psu = "adjust")

# Raw ENDES modules (not versioned). Default: the private vault copied under F2-04.
# Override with the environment variable ENDES_RAW (folder with one sub-folder per year).
RAW_DIR <- Sys.getenv("ENDES_RAW", unset = here("boveda", "datos", "raw"))
DATA_DIR <- here("analysis_v2", "data")      # derived individual-level files (git-ignored)
RES_DIR <- here("results_v2")                # aggregate CSV results (versioned)
FIG_DIR <- here("analysis_v2", "figures")
TAB_DIR <- here("analysis_v2", "tables")
for (d in c(DATA_DIR, RES_DIR, FIG_DIR, TAB_DIR)) dir.create(d, showWarnings = FALSE, recursive = TRUE)

YEARS <- 2009:2024        # F2-22 (2026-11-30): pooled 2009-2024; v1 used 2016-2022
V1_YEARS <- 2016:2022
SEED <- 20261130
set.seed(SEED)

# Read selected variables of one ENDES module for one year.
# Variable-name case differs between years (upper in some rounds, lower in others),
# and file extension case differs too (.SAV / .sav): both are normalised here.
read_endes <- function(year, module, vars) {
  f <- list.files(file.path(RAW_DIR, year), pattern = paste0("^", module, "\\.sav$"),
                  ignore.case = TRUE, full.names = TRUE)
  if (length(f) != 1) stop("Module ", module, " not found (or duplicated) for ", year, " in ", RAW_DIR)
  nm <- names(read_sav(f, n_max = 0))
  sel <- nm[tolower(nm) %in% tolower(vars)]
  d <- read_sav(f, col_select = all_of(sel))
  names(d) <- tolower(names(d))
  missing_vars <- setdiff(tolower(vars), names(d))
  for (v in missing_vars) d[[v]] <- NA      # variable absent in that round
  d$year <- year
  d
}

# Value labels as character (the equivalent of rio::characterize used in v1).
lab <- function(x) as.character(as_factor(x, levels = "labels"))
num <- function(x) as.numeric(zap_labels(x))
