# analysis_v2 — corrected analysis (version 2)

Corrected and re-estimated analysis of the effect of maternal affiliation to SIS (Seguro Integral
de Salud), compared with no health insurance, on cumulative mortality up to 12 months of age,
ENDES 2009–2024 pooled (decision F2-22; until 30 November 2026 the period was 2016–2022, the one of
the 2024 analysis). The 2024 code in the repository root is left untouched (tag `v1.0.0`);
every difference between both versions is explained in `report_v1_vs_v2.qmd`.

## Run

From the repository root:

```
Rscript analysis_v2/run_all.R
```

Requirements: R 4.6 and the packages in `analysis_v2/renv.lock`
(`renv::restore(lockfile = "analysis_v2/renv.lock")`), Quarto for the two reports, and the ENDES
2009–2024 `.SAV` modules REC0111, REC21, REC41, REC42 and RE516171 in one folder per year
(default `boveda/datos/raw/<year>/`, which is not versioned; set `ENDES_RAW` to use another
folder). `data_acquisition/` rebuilds 2016–2022 from the INEI downloads;
`R/00_acquire_extra_years.R` (not run by `run_all.R`) copies the INEI zips of 2009–2015 and
2023–2024 from a local INEI catalog vault into the private vault and extracts the `.SAV` files. The full run takes about
two and a half hours on 8 cores, almost all of it the bootstrap replicates (1000 for the complete-case analysis
and 1000 within each of the 5 imputations; `B_REPS`, `MI_M`, `N_CORES`).

## Steps

| Script | Does | Findings / decisions |
|---|---|---|
| `R/00_setup.R` | paths (`here()`), seed, case-insensitive module reader, years 2009–2024 | H14, H15, F2-03, F2-04, F2-22 |
| `R/00_acquire_extra_years.R` | 2009–2015 and 2023–2024 INEI zips → vault (sha256, manifest) → `.SAV` (run once, by hand) | F2-22, F2-23 |
| `R/01_build_data.R` | analytic file (last live birth aged ≤ 12 months at the interview); selection flow by year (`results_v2/flow.csv`) and exact rebuild of the v1 flow (n = 95 644) | H2, H3, H9, H12, R1-08, F2-05, F2-17 |
| `R/02_missing.R` | missing propensity-score covariates, before any effect | H18, F2-02, F2-09 |
| `R/mest.R`, `R/validate_mest.R` | M-estimation (sandwich) for the IPW pooled logistic model, validated against `WeightIt::glm_weightit` | F2-01, F2-08 (comparison only) |
| `R/estimate_fns.R` | shared estimation functions: person-month data, PS and ATT weights, pooled logistic hazard model, risks/RR/RD at 1–12 months, Rao–Wu design bootstrap | H1, H4, H6, H7, H8, H10, H11, H13, R1-07, F2-10–F2-16 |
| `R/03_estimate.R` | complete-case analysis (sensitivity) with design bootstrap; M-estimation and weighted life table | F2-09 |
| `R/06_mi.R` | **primary analysis**: multiple imputation of mother tongue and work status (mice, m = 5), design bootstrap within each imputation (pooled analysis and each SIS eligibility era), pooled-percentile intervals, variance rule F2-21; `MI_STAGE=pilot` estimates the fraction of missing information, `MI_STAGE=pool` re-pools saved replicates | chat decision 10, F2-18, F2-19, F2-21, F2-22 |
| `R/04_tables_figures.R` | `results_v2/*.csv` (same layout as `results/`), English figures, Figure 1 flow diagram | R1-10, H16, F2-05 |
| `R/05_decomposition.R` | from v1 to v2 one correction at a time, within the ≤ 12-month population | report |
| `supplement_methods.qmd` | supplementary methods (English) | F2-06 |
| `report_v1_vs_v2.qmd` | v1 vs v2, number by number (Spanish) | |
| `strobe_checklist.csv` | STROBE cross-sectional checklist; manuscript locations pending | F2-07 |

Findings H1–H18 are listed in the manuscript repository (`docs/hallazgos_codigo.md`); decisions
in `docs/decisions/` there (gates `manuscrito-r1` and `fase2-analisis`).
