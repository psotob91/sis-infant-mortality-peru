# Reading the ENDES modules (SPSS files).

num <- function(x) as.numeric(zap_labels(x))
lab <- function(x) as.character(as_factor(x, levels = "labels"))

# Paths of the modules of one round. The case of the extension differs between rounds.
raw_files <- function(year, raw_dir) {
  modules <- c(MODULES, if (year == 2012) "RECH23")
  vapply(modules, function(m) {
    f <- list.files(file.path(raw_dir, year), pattern = paste0("^", m, "\\.sav$"),
                    ignore.case = TRUE, full.names = TRUE)
    if (length(f) != 1) stop("Module ", m, " of ", year, " not found in ", raw_dir,
                             " (see data_acquisition/README.md)")
    f
  }, "", USE.NAMES = FALSE)
}

sha256 <- function(path) {
  con <- file(path, "rb"); on.exit(close(con))
  paste(as.character(openssl::sha256(con)), collapse = "")
}

# Compare the files of one round with the inventory. Stops if a file is not the one analysed.
verify_files <- function(files, year, inventory, verify = TRUE) {
  if (!verify) return("not verified")
  inv <- inventory[inventory$year == year, ]
  module <- toupper(sub("\\.sav$", "", basename(files), ignore.case = TRUE))
  expected <- inv$sav_sha256[match(module, inv$sav)]
  bad <- files[is.na(expected) | vapply(files, sha256, "") != expected]
  if (length(bad)) stop("SHA-256 differs from data_acquisition/endes_files.csv: ", paste(bad, collapse = ", "))
  "verified"
}

# Selected variables of one module. The case of the variable names differs between rounds; a
# variable absent in a round is returned as missing.
read_module <- function(files, year, module, vars) {
  f <- files[toupper(sub("\\.sav$", "", basename(files), ignore.case = TRUE)) == module]
  nm <- names(read_sav(f, n_max = 0))
  d <- read_sav(f, col_select = all_of(nm[tolower(nm) %in% tolower(vars)]))
  names(d) <- tolower(names(d))
  for (v in setdiff(tolower(vars), names(d))) d[[v]] <- NA
  d$year <- year
  d
}

# One row per birth of the five years before the interview (REC41), with the variables of the
# mother and of the birth.
read_round <- function(files, year, verified) {
  stopifnot(verified %in% c("verified", "not verified"))
  get <- function(module, vars) read_module(files, year, module, vars)
  woman <- get("REC0111", c("caseid", "v001", "v002", "v005", "v005a", "v008", "v012", "v013", "v015",
                            "v021", "v022", "v023", "v024", "v025", "v106", "v131", "v190", "v191"))
  birth <- get("REC21", c("caseid", "bidx", "bord", "b0", "b3", "b4", "b5", "b7", "q220a"))
  care <- get("REC41", c("caseid", "midx", "m13", "m14"))
  insurance <- get("REC42", c("caseid", "v481", "v481d", "v481e", "v481f", "v481g", "v481h", "v481x"))
  union <- get("RE516171", c("caseid", "v502", "v731"))
  # S413: "During the pregnancy, were you affiliated to the SIS?" (0 no, 1 yes); one row per birth
  # of REC94 (idx94 = birth index), asked about the last birth only
  preg <- get("REC94", c("caseid", "idx94", "s413")) %>%
    transmute(cid = str_trim(caseid), midx = num(idx94), s413 = num(s413), in_rec94 = 1, year)
  stopifnot(!anyDuplicated(preg[, c("cid", "midx")]))
  department <- woman %>% transmute(caseid, v024_lab = lab(v024))
  care %>%
    left_join(birth, by = c("caseid", "midx" = "bidx", "year")) %>%
    left_join(woman, by = c("caseid", "year")) %>%
    left_join(department, by = "caseid") %>%
    left_join(insurance, by = c("caseid", "year")) %>%
    left_join(union, by = c("caseid", "year")) %>%
    mutate(cid = str_trim(caseid), midx_n = num(midx)) %>%
    left_join(preg, by = c("cid", "midx_n" = "midx", "year")) %>%
    select(-cid, -midx_n) %>%
    mutate(across(c(midx, bord, b0, b3, b4, b5, b7, q220a, m13, m14, v005, v005a, v008, v012, v013, v015,
                    v021, v022, v023, v024, v025, v106, v131, v190, v191, v481, v481d, v481e, v481f,
                    v481g, v481h, v481x, v502, v731), num))
}

# Round 2012: asset score recomputed from the household module.
# The wealth score published by INEI for 2012 (V191, HV271) is truncated: scores below -99,999 are
# stored as missing, i.e. the poorest part of the distribution. The first principal component of the
# household assets, dwelling materials, water, sanitation, cooking fuel and lighting in RECH23
# (standardised indicators; categories with fewer than 30 households dropped; missing indicators set
# to the mean) is used ONLY to order the households whose published score is truncated.
# Returns the score and its agreement with the published score where this exists.
recompute_wealth_2012 <- function(files) {
  h <- read_sav(files[toupper(basename(files)) == "RECH23.SAV"])
  names(h) <- toupper(names(h))
  bin <- c("HV206", "HV207", "HV208", "HV209", "HV210", "HV211", "HV212", "HV221", "HV243A", "HV243C",
           "HV243D", "HV244", "HV246", "SH61A", "SH61B", "SH61C", "SH61D", "SH61E", "SH61J", "SH61K",
           "SH61L", "SH61M", "SH61N", "SH61O", "SH61P", "SH61Q", "SH61R", "SH61S")
  cat <- c("HV201", "HV205", "HV213", "HV214", "HV215", "HV226", "SH70")
  x <- h %>% transmute(hhid = str_trim(HHID), hv270 = num(HV270), hv271 = num(HV271),
                       across(all_of(c(bin, cat, "HV216")), num)) %>% filter(!is.na(hv270))
  X <- cbind(sapply(bin, function(v) as.numeric(x[[v]] == 1)), HV216 = pmin(x$HV216, 6))
  for (v in cat) {
    f <- factor(x[[v]]); tb <- table(f)
    for (l in names(tb)[tb >= 30]) X <- cbind(X, setNames(data.frame(as.numeric(f == l)), paste0(v, "_", l)))
  }
  X <- as.matrix(X)
  for (j in seq_len(ncol(X))) X[is.na(X[, j]), j] <- mean(X[, j], na.rm = TRUE)
  X <- X[, apply(X, 2, sd) > 0]
  pc <- prcomp(X, center = TRUE, scale. = TRUE)
  s <- pc$x[, 1]; pub <- !is.na(x$hv271)
  if (cor(s[pub], x$hv271[pub]) < 0) s <- -s
  q1 <- pub & x$hv270 == 1
  check <- tibble(households = nrow(x), indicators = ncol(X),
                  variance_pc1_pct = 100 * summary(pc)$importance[2, 1],
                  households_truncated = sum(!pub),
                  spearman_published = cor(s[pub], x$hv271[pub], method = "spearman"),
                  truncated_below_median_of_published_q1_pct = 100 * mean(s[!pub] < median(s[q1])),
                  auc_truncated_below_published_q1 = mean(outer(s[!pub], s[q1], "<")))
  list(score = tibble(year = 2012, hhid = x$hhid, wealth_re = s), check = check)
}
