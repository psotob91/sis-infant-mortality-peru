# Feasibility — where can more information (deaths among the uninsured) come from? Counts and
# PROJECTED SE of the log RR (same calibration as 02_projection.R) by age window at the interview
# (12, 23, 35, 59 completed months) and by years. Counts only; no effect is estimated.
source(here::here("analysis_v2", "R", "00_setup.R"))
src <- readLines(here("analysis_v2", "feasibility", "01_counts.R"))
stop_at <- grep("^all <- map_dfr", src) - 1
txt <- paste(src[1:stop_at], collapse = "\n")
txt <- sub("age_m <= 12,", "age_m <= MAXAGE,", txt, fixed = TRUE)
eval(parse(text = txt))

res <- list()
for (MAXAGE in c(12, 23, 35, 59)) {
  a <- map_dfr(2009:2024, one_year)
  for (nm in c("2016-2022", "2015-2024", "2009-2024")) {
    yrs <- switch(nm, "2016-2022" = 2016:2022, "2015-2024" = 2015:2024, "2009-2024" = 2009:2024)
    s <- a %>% filter(year %in% yrs)
    res[[paste(MAXAGE, nm)]] <- tibble(max_age_months = MAXAGE, years = nm, children = nrow(s),
      n_none = sum(s$tto == 0), neo_none = sum(s$neo & s$tto == 0), neo_sis = sum(s$neo & s$tto == 1),
      d12_none = sum(s$d12 & s$tto == 0), d12_sis = sum(s$d12 & s$tto == 1))
  }
}
k <- read_csv(file.path(RES_DIR, "feasibility", "precision_projection.csv"), show_col_types = FALSE)
out <- bind_rows(res) %>%
  mutate(se_logrr_neo = k$k_neo[1] * sqrt(1 / neo_none + 1 / neo_sis),
         se_logrr_d12 = k$k_d12[1] * sqrt(1 / d12_none + 1 / d12_sis),
         se_rel_to_current_neo = se_logrr_neo / se_logrr_neo[max_age_months == 12 & years == "2016-2022"],
         ci_ratio_neo = exp(2 * 1.96 * se_logrr_neo))
write_csv(out, file.path(RES_DIR, "feasibility", "power_options_grid.csv"))
print(out, width = 200)
