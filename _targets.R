# Analysis pipeline. From the repository root:
#
#   Rscript run.R              # = targets::tar_make()
#   targets::tar_visnetwork()  # graph of the pipeline and state of each step
#
# targets stores each step in _targets/ and runs again only what depends on a file, a function or a
# value that changed. The settings are in R/config.R.

library(targets)
tar_source("R")
cfg <- run_settings()

tar_option_set(
  packages = PIPELINE_PACKAGES,
  controller = crew::crew_controller_local(workers = cfg$workers, seconds_idle = 60),
  storage = "worker", retrieval = "worker", memory = "transient", garbage_collection = 1
)
options(dplyr.summarise.inform = FALSE)

res_dir <- file.path(cfg$out_dir, "results")
fig_dir <- file.path(cfg$out_dir, "figures")
rep_dir <- file.path(res_dir, "replicates")

# ---- Bootstrap: drawn in cached batches, or read from results/replicates ------------------------
bootstrap_targets <- if (cfg$bootstrap == "run") list(
  tar_target(states12, bootstrap_states(sets12[[1]]$d, B_main, SEED), iteration = "list"),
  tar_target(states23, bootstrap_states(sets23[[1]]$d, B_sens, SEED + 23), iteration = "list"),
  tar_target(states35, bootstrap_states(sets35[[1]]$d, B_sens, SEED + 35), iteration = "list"),
  tar_target(batch12, bootstrap_batch(states12, sets12, engine), pattern = map(states12)),
  tar_target(batch23, bootstrap_batch(states23, sets23[1], engine), pattern = map(states23)),
  tar_target(batch35, bootstrap_batch(states35, sets35[1], engine), pattern = map(states35)),
  tar_target(saved12, save_replicates(batch12, 12, B_main, SEED, sets12[[1]]$d, rep_dir), format = "file"),
  tar_target(saved23, save_replicates(batch23, 23, B_sens, SEED + 23, sets23[[1]]$d, rep_dir), format = "file"),
  tar_target(saved35, save_replicates(batch35, 35, B_sens, SEED + 35, sets35[[1]]$d, rep_dir), format = "file")
) else {
  stored <- function(w) substitute(file.path(DIR, paste0("bootstrap_w", W, c(".csv.gz", ".json"))),
                                   list(DIR = cfg$replicates, W = w))
  list(
    tar_target_raw("saved12", stored(12), format = "file"),
    tar_target_raw("saved23", stored(23), format = "file"),
    tar_target_raw("saved35", stored(35), format = "file")
  )
}

list(
  # ---- Settings and versions that enter the results ---------------------------------------------
  tar_target_raw("B_main", cfg$B_main),
  tar_target_raw("B_sens", cfg$B_sens),
  tar_target(engine, engine_versions(), cue = tar_cue("always"), deployment = "main"),

  # ---- Data ----------------------------------------------------------------------------------------
  tar_target(inventory_file, "data_acquisition/endes_files.csv", format = "file"),
  tar_target(inventory, read_csv(inventory_file, show_col_types = FALSE)),
  tar_target(round, YEARS),
  tar_target_raw("raw", substitute(raw_files(round, RAW), list(RAW = cfg$raw_dir)),
                 pattern = quote(map(round)), format = "file", iteration = "list", deployment = "main"),
  tar_target_raw("verified", substitute(verify_files(raw, round, inventory, VERIFY), list(VERIFY = cfg$verify)),
                 pattern = quote(map(raw, round)), iteration = "list"),
  tar_target(round_data, read_round(raw, round, verified), pattern = map(raw, round, verified), iteration = "list"),
  tar_target(wealth_2012, recompute_wealth_2012(raw[[which(YEARS == 2012)]])),
  tar_target(births, derive_variables(round_data, wealth_2012$score)),
  tar_target(flow, selection_flow(births)),
  tar_target(analytic, build_analytic(births, flow)),
  tar_target(d12, analytic %>% filter(window == 12)),
  tar_target(missing, missing_data(births, analytic)),

  # ---- Estimates -------------------------------------------------------------------------------------
  tar_target(sets12, subset_analyses(analytic, 12)),
  tar_target(sets23, subset_analyses(analytic, 23)),
  tar_target(sets35, subset_analyses(analytic, 35)),
  tar_target(fits12, estimate_window(sets12, 12, engine)),
  tar_target(fits23, estimate_window(sets23, 23, engine)),
  tar_target(fits35, estimate_window(sets35, 35, engine)),
  bootstrap_targets,
  tar_target(boot12, read_replicates(saved12, 12, B_main, SEED, sets12[[1]]$d)),
  tar_target(boot23, read_replicates(saved23, 23, B_sens, SEED + 23, sets23[[1]]$d)),
  tar_target(boot35, read_replicates(saved35, 35, B_sens, SEED + 35, sets35[[1]]$d)),
  tar_target(effects, collect_effects(fits12, fits23, fits35, boot12, boot23, boot35)),
  tar_target(analysis_sets, collect_sets(fits12, fits23, fits35)),
  tar_target(primary, sets12[[1]]),                  # primary sample
  tar_target(primary_fit, fits12[[1]]$point),        # its weights and point estimates

  # ---- Validation, diagnostics and sensitivity analyses --------------------------------------------
  tar_target(validation, bind_rows(validate_mestimation(primary$d), check_aggregation(primary, primary_fit))),
  tar_target(diagnostics, list(
    by_round = describe_rounds(d12),
    risks_crude_design_att = unadjusted_risks(sets12, fits12),
    weights_support = describe_weights(primary, primary_fit),
    positivity_balance = positivity_balance(sets12, fits12),
    balance_primary = balance_primary(primary_fit$W),
    km_weighted = life_table_weighted(primary, primary_fit$rw),
    events_by_month = events_by_month(primary),
    exposure_pregnancy_by_interview = exposure_by_insurance(d12),
    pregnancy_descriptive = describe_pregnancy(d12),
    dates_interview_birth = describe_dates(d12),
    births_before_direct_enrolment = births_before_enrolment(d12))),
  tar_target(sensitivity, list(
    influence = influence_of_deaths(sets12, fits12),
    sensitivity_interview_month = sensitivity_interview_month(primary, primary_fit),
    sensitivity_weight_truncation = sensitivity_truncation(primary, primary_fit),
    sensitivity_cluster_panel = sensitivity_clusters(primary),
    sensitivity_exposure_at_interview = sensitivity_exposure(d12))),

  # ---- Tables -------------------------------------------------------------------------------------------
  tar_target(deaths, deaths_by_month(sets12)),
  tar_target(table1, table1_and_outcomes(primary$d)),
  tar_target(events, events_by_group(analysis_sets)),
  tar_target(forest, forest_data(effects, events)),
  tar_target_raw("results", substitute(write_results(c(
    list(flow = flow, wealth_2012_recomputed = wealth_2012$check), missing,
    list(analysis_sets = analysis_sets, effects = effects,
         heterogeneity_regimes = regime_heterogeneity(effects, boot12),
         bootstrap_info = bootstrap_summary(list(sets12, sets23, sets35), list(boot12, boot23, boot35),
                                            c(B_main, B_sens, B_sens), SEED + c(0, 23, 35)),
         evalues = evalue_table(effects), validation = validation),
    diagnostics, sensitivity, table1,
    list(table2_effects = table2_effects(effects, deaths), tableS1_effects = tableS1_effects(effects, deaths),
         events_by_group = events, forest_effects = forest)), DIR), list(DIR = res_dir)), format = "file"),
  tar_target(lockfile, "renv.lock", format = "file"),
  tar_target_raw("versions", substitute({
    engine; write_results(list(software_versions = software_versions(lockfile)), DIR)
  }, list(DIR = res_dir)), format = "file"),

  # ---- Figures ------------------------------------------------------------------------------------------
  tar_target_raw("fig_flow", substitute(figure_flow(flow, events, primary$d, DIR), list(DIR = fig_dir)), format = "file"),
  tar_target_raw("fig_forest", substitute(figure_forest(forest, DIR), list(DIR = fig_dir)), format = "file"),
  tar_target_raw("fig_cumrisk", substitute(figure_cumulative_risk(effects, DIR), list(DIR = fig_dir)), format = "file"),
  tar_target_raw("fig_love", substitute(figure_love(diagnostics$balance_primary, DIR), list(DIR = fig_dir)), format = "file"),
  tar_target_raw("fig_support", substitute(figure_support(primary_fit$W, DIR), list(DIR = fig_dir)), format = "file"),
  tar_target_raw("fig_ecdf", substitute(figure_ecdf(primary_fit$W, primary$d, DIR), list(DIR = fig_dir)), format = "file")
)
