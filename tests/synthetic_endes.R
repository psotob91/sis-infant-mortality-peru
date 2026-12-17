# Synthetic ENDES files to test the pipeline without microdata. They imitate the names, codes and
# structure of the modules, not their distributions: mortality is far higher than in Peru so that few
# women are enough to fit every model. The estimates obtained from them have no meaning.

make_synthetic_endes <- function(dir, years = 2010:2024, psu_per_stratum = 3, women_per_psu = 12, seed = 1) {
  set.seed(seed)
  departments <- c("Cusco" = 8, "Lima " = 15, "Loreto" = 16, "Piura" = 20, "Puno" = 21)
  for (y in years) {
    g <- expand.grid(w = seq_len(women_per_psu), psu = seq_len(psu_per_stratum), area = 1:2, dep = unname(departments))
    n <- nrow(g)
    v021 <- as.integer(interaction(g$psu, g$area, g$dep, drop = TRUE))
    hh <- sprintf("%09d%03d", v021, g$w)
    caseid <- paste0(hh, sprintf("%3d", 1))
    wealth <- rnorm(n) + (g$area == 1)
    q <- as.integer(cut(wealth, quantile(wealth, 0:5 / 5), include.lowest = TRUE))
    v191 <- if (y == 2012) ifelse(wealth < quantile(wealth, 0.1), NA, wealth * 1e5) else if (y <= 2017) wealth * 1e5 else wealth
    cmc <- (y - 1900) * 12 + sample(3:11, n, TRUE)
    tongue <- if (y <= 2016) sample(1:4, n, TRUE, c(6, 2, 1, 1)) else sample(c(10, 1, 2, 5), n, TRUE, c(6, 2, 1, 1))
    phone <- y %in% 2020:2021 & runif(n) < 0.3
    age <- sample(15:45, n, TRUE)
    ins <- sample(c("sis", "none", "other"), n, TRUE, c(0.65, 0.25, 0.10))
    s413 <- ifelse(runif(n) < ifelse(ins == "sis", 0.85, 0.35), 1, 0)

    a <- sample(0:35, n, TRUE, c(rep(4, 13), rep(1, 23)))                  # age in months of the last birth
    k <- ifelse(runif(n) < 0.12, 0, rgeom(n, 0.015))                        # month of death, if observed
    dead <- k <= a & k <= 59
    last <- data.frame(CASEID = caseid, BIDX = 1, BORD = pmin(1 + rpois(n, 1), 9), B0 = rbinom(n, 1, 0.1), B3 = cmc - a,
                       B4 = sample(1:2, n, TRUE), B5 = ifelse(dead, 0, 1), B7 = ifelse(dead, k, NA),
                       Q220A = sample(7:9, n, TRUE, c(1, 2, 12)))
    prev <- last[last$BORD > 1 & runif(n) < 0.2, ]
    prev$BIDX <- 2; prev$BORD <- prev$BORD - 1; prev$B3 <- prev$B3 - 24; prev$B5 <- 1; prev$B7 <- NA
    births <- rbind(last, prev)
    if (y < 2018) births$Q220A <- NULL

    ins01 <- function(x) ifelse(x, 1, 0)
    out <- list(
      REC0111 = data.frame(CASEID = caseid, V001 = v021, V002 = g$w, V005 = round(runif(n, 0.4, 2) * 1e6), V005A = 1,
                           V008 = cmc, V012 = age, V013 = (age - 10) %/% 5, V015 = ifelse(runif(n) < 0.02, 2, 1),
                           V021 = v021, V022 = as.integer(interaction(g$area, g$dep)), V023 = g$dep,
                           V025 = g$area, V106 = sample(0:3, n, TRUE, c(1, 3, 5, 3)), V131 = tongue, V190 = q, V191 = v191),
      REC21 = births,
      REC41 = data.frame(CASEID = births$CASEID, MIDX = births$BIDX, M13 = sample(1:8, nrow(births), TRUE),
                         M14 = sample(c(0:10, 98), nrow(births), TRUE)),
      REC42 = data.frame(CASEID = caseid, V481 = ins01(ins != "none"), V481D = ins01(ins == "other"), V481E = 0, V481F = 0,
                         V481G = ins01(ins == "sis"), V481H = 0, V481X = 0),
      RE516171 = data.frame(CASEID = caseid, V502 = sample(0:2, n, TRUE, c(1, 6, 1)), V731 = sample(0:3, n, TRUE)),
      REC94 = data.frame(CASEID = caseid, IDX94 = 1, S413 = ifelse(phone, NA, s413))
    )
    out$REC0111$V024 <- haven::labelled(g$dep, departments)
    if (y == 2012) {
      bin <- c(paste0("HV", c(206:212, 221)), paste0("HV243", c("A", "C", "D")), "HV244", "HV246",
               paste0("SH61", c("A", "B", "C", "D", "E", "J", "K", "L", "M", "N", "O", "P", "Q", "R", "S")))
      cat <- c("HV201", "HV205", "HV213", "HV214", "HV215", "HV226", "SH70")
      h <- data.frame(HHID = hh, HV270 = q, HV271 = v191, HV216 = sample(1:5, n, TRUE))
      for (v in bin) h[[v]] <- rbinom(n, 1, plogis(wealth))
      for (v in cat) h[[v]] <- ifelse(wealth + rnorm(n) > 0.5, 11, 21)
      out$RECH23 <- h
    }
    d <- file.path(dir, y); dir.create(d, recursive = TRUE, showWarnings = FALSE)
    for (m in names(out)) haven::write_sav(out[[m]], file.path(d, paste0(m, ".SAV")))
  }
  invisible(dir)
}
