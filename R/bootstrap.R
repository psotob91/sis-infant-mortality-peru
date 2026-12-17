# Design bootstrap: Rao-Wu rescaled bootstrap of PSUs within strata
# (surveybootstrap::rescaled.bootstrap.sample), in batches that can be cached one by one.
#
# The whole estimation, propensity score included, is repeated in each replicate. The replicate
# weights are drawn once for a pooled sample, and each set of rounds is estimated with them, so that
# contrasts between sets use the same replicates. The sets are whole rounds and the strata are
# specific to the round, so each set receives a valid replicate of its own design.
#
# bootstrap_states() records the state of the random number generator at the start of each batch; a
# batch therefore gives the same replicates whatever the order, the process or the number of cores.

# Strata: round x department x area; a stratum with a single PSU is merged with the stratum of the
# other area of the same round and department.
boot_strata <- function(d) {
  s <- paste(d$year, d$region, d$urban, sep = "-")
  npsu <- tapply(d$psu, s, function(x) length(unique(x)))
  single <- s %in% names(npsu)[npsu == 1]
  s[single] <- paste(d$year, d$region, 1 - d$urban, sep = "-")[single]
  stopifnot(min(tapply(d$psu, s, function(x) length(unique(x)))) >= 2)
  list(strata = s, merged = sum(npsu == 1), children = sum(single))
}

draw_replicates <- function(d, B) {
  d$strata_boot <- boot_strata(d)$strata
  surveybootstrap::rescaled.bootstrap.sample(survey.data = d, survey.design = ~ psu + strata(strata_boot),
                                             num.reps = B)
}

# List with one element per batch: first replicate, number of replicates and generator state.
bootstrap_states <- function(d, B, seed, chunk = BOOT_CHUNK) {
  old <- get0(".Random.seed", globalenv(), inherits = FALSE)
  on.exit(if (!is.null(old)) assign(".Random.seed", old, globalenv()))
  set.seed(seed, kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
  starts <- seq(1, B, by = chunk)
  out <- vector("list", length(starts))
  for (i in seq_along(starts)) {
    size <- min(chunk, B - starts[i] + 1)
    out[[i]] <- list(start = starts[i], size = size, state = get(".Random.seed", globalenv()))
    if (i < length(starts)) draw_replicates(d, size)
  }
  out
}

# Estimates of one batch, for every set of rounds in `sets` (the first one is the pooled sample).
# A replicate whose model cannot be fitted is left out and counted (reps_ok).
bootstrap_batch <- function(batch, sets, engine) {
  old <- get0(".Random.seed", globalenv(), inherits = FALSE)
  on.exit(if (!is.null(old)) assign(".Random.seed", old, globalenv()))
  d <- sets[[1]]$d
  assign(".Random.seed", batch$state, globalenv())
  reps <- draw_replicates(d, batch$size)
  map_dfr(seq_len(batch$size), function(j) {
    sw <- numeric(nrow(d)); sw[reps[[j]]$index] <- d$wt_v005[reps[[j]]$index] * reps[[j]]$weight.scale
    map_dfr(names(sets), function(nm) {
      e <- tryCatch(fit_once(sets[[nm]], sw[sets[[nm]]$rows])$est, error = function(e) NULL)
      if (is.null(e)) return(NULL)
      e %>% mutate(rep = batch$start + j - 1, subset = nm)
    })
  })
}

# ---- Saved replicates (aggregated results, without individual data) -----------------------------
# The fingerprint identifies the data from which the replicates were drawn.
sample_fingerprint <- function(d) {
  x <- d[, c("year", "psu", "region", "urban", "wt_v005", "tto", "dead", "age_death_m", "age_m")]
  x <- lapply(x, function(v) if (is.numeric(v)) sprintf("%.10g", v) else as.character(v))
  digest::digest(paste(unlist(x), collapse = "|"), algo = "sha256", serialize = FALSE)
}
save_replicates <- function(boot, window, B, seed, d, dir) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  f <- file.path(dir, paste0("bootstrap_w", window, c(".csv.gz", ".json")))
  write_csv(boot %>% select(subset, rep, time, risk0, risk1), f[1])
  jsonlite::write_json(list(window = window, B = B, seed = seed, sample_sha256 = sample_fingerprint(d),
                            engine = as.list(engine_versions())), f[2], auto_unbox = TRUE, pretty = TRUE)
  f
}
read_replicates <- function(files, window, B, seed, d) {
  meta <- jsonlite::read_json(grep("json$", files, value = TRUE))
  if (meta$sample_sha256 != sample_fingerprint(d))
    stop("The saved replicates (window ", window, ") were drawn from other data. Use SIS_BOOTSTRAP=run.")
  if (meta$B != B || meta$seed != seed)
    stop("The saved replicates (window ", window, ") have B = ", meta$B, " and seed = ", meta$seed)
  read_csv(grep("csv.gz$", files, value = TRUE), show_col_types = FALSE) %>%
    mutate(logrr = log(risk1 / risk0), rd = risk1 - risk0)
}

# ---- Confidence limits ---------------------------------------------------------------------------
# Bias-corrected percentile (z0 = normal quantile of the share of replicates below the estimate;
# limits at the pnorm(2 z0 + z_alpha) quantiles) and plain percentile.
boot_ci <- function(x, est, level = 0.95) {
  x <- x[is.finite(x)]
  a <- c((1 - level) / 2, 1 - (1 - level) / 2)
  z0 <- qnorm(mean(x < est) + 0.5 * mean(x == est))
  bc <- quantile(x, pnorm(2 * z0 + qnorm(a)), names = FALSE)
  pc <- quantile(x, a, names = FALSE)
  c(bc_lo = bc[1], bc_hi = bc[2], pct_lo = pc[1], pct_hi = pc[2], se = sd(x), z0 = z0, n = length(x))
}
add_ci <- function(est, boot) {
  long <- c("risk0", "risk1", "logrr", "rd")
  ci <- est %>% select(subset, window, time, all_of(long)) %>%
    pivot_longer(all_of(long), names_to = "q", values_to = "est") %>%
    left_join(boot %>% pivot_longer(all_of(long), names_to = "q", values_to = "b") %>%
                group_by(subset, time, q) %>% summarise(b = list(b), .groups = "drop"),
              by = c("subset", "time", "q")) %>%
    mutate(ci = map2(b, est, ~ as_tibble_row(boot_ci(.x, .y)))) %>% select(-b, -est) %>% unnest(ci) %>%
    pivot_wider(names_from = q, values_from = c(bc_lo, bc_hi, pct_lo, pct_hi, se, z0, n),
                names_glue = "{q}_{.value}")
  est %>% left_join(ci, by = c("subset", "window", "time")) %>%
    mutate(rr_bc_lo = exp(logrr_bc_lo), rr_bc_hi = exp(logrr_bc_hi),
           rr_pct_lo = exp(logrr_pct_lo), rr_pct_hi = exp(logrr_pct_hi), reps_ok = logrr_n)
}

# All the estimates. Window 12: limits for the four sets of rounds. Windows 23 and 35: limits for the
# pooled rounds, point estimates by regime.
collect_effects <- function(fits12, fits23, fits35, boot12, boot23, boot35) {
  sens <- function(fits, boot) bind_rows(add_ci(fits[["2010-2024"]]$est, boot), map_dfr(fits[-1], "est"))
  bind_rows(add_ci(map_dfr(fits12, "est"), boot12), sens(fits23, boot23), sens(fits35, boot35))
}
collect_sets <- function(...) map_dfr(list(...), function(fits) map_dfr(fits, "info"))

# Ratio of risk ratios, rounds 2015-2024 over 2010-2014, from paired replicates.
regime_heterogeneity <- function(effects, boot) {
  two <- c("2010-2014", "2015-2024")
  wide <- function(x, id) x %>% filter(subset %in% two, time %in% c(1, 12)) %>%
    select(all_of(id), subset, logrr) %>% pivot_wider(names_from = subset, values_from = logrr)
  wide(boot, c("rep", "time")) %>% mutate(diff = `2015-2024` - `2010-2014`) %>%
    group_by(time) %>% summarise(b = list(diff)) %>%
    left_join(wide(effects %>% filter(window == 12), "time") %>%
                transmute(time, est = `2015-2024` - `2010-2014`), by = "time") %>%
    mutate(ci = map2(b, est, ~ as_tibble_row(boot_ci(.x, .y)))) %>% select(-b) %>% unnest(ci) %>%
    transmute(time, ratio_of_rr = exp(est), bc_lo = exp(bc_lo), bc_hi = exp(bc_hi),
              pct_lo = exp(pct_lo), pct_hi = exp(pct_hi), se_log = se, reps_ok = n)
}

bootstrap_summary <- function(sets, boots, B, seeds) {
  pmap_dfr(list(WINDOWS, sets, boots, B, seeds), function(w, s, b, B, seed) {
    st <- boot_strata(s[[1]]$d)
    tibble(window = w, B = B, successful = n_distinct(b$rep), singleton_strata_merged = st$merged,
           children_affected = st$children,
           type = "Rao-Wu rescaled, surveybootstrap::rescaled.bootstrap.sample",
           strata = "year x department x area", psu = "year-V021", seed = seed,
           interval = "bias-corrected percentile (primary); percentile")
  })
}
