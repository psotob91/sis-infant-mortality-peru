# SIS affiliation during pregnancy and infant mortality in Peru (ENDES 2010–2024)

[![check](https://github.com/psotob91/sis-infant-mortality-peru/actions/workflows/check.yaml/badge.svg)](https://github.com/psotob91/sis-infant-mortality-peru/actions/workflows/check.yaml)
[![docker](https://github.com/psotob91/sis-infant-mortality-peru/actions/workflows/docker.yaml/badge.svg)](https://github.com/psotob91/sis-infant-mortality-peru/actions/workflows/docker.yaml)
[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.25330584.svg)](https://doi.org/10.5281/zenodo.25330584)
[![Code licence: MIT](https://img.shields.io/badge/code-MIT-blue.svg)](LICENSE)
[![Results licence: CC BY 4.0](https://img.shields.io/badge/results-CC%20BY%204.0-blue.svg)](results/LICENSE.md)

R code, aggregated results and figures of the study:

> Soto-Becerra P, Espinola Sánchez M, Racchumí-Vela A, Jumpa Santamaría M, Maguiña Quispe JL, Segundo Paredes J,
> Ugarte Ubilluz O.
> *Affiliation to Peru's subsidized Comprehensive Health Insurance (SIS) during pregnancy and neonatal and infant
> mortality: a propensity score-weighted analysis of national surveys, 2010–2024.* Manuscript, 2026.

With this repository and the public survey files you can obtain every estimate, table and figure of the article.

## The study at a glance

| | |
|---|---|
| **Question** | Effect of maternal affiliation to the *Seguro Integral de Salud* (SIS) during pregnancy on death in the first 12 months of life |
| **Data** | Demographic and Family Health Survey of Peru (ENDES), rounds 2010–2024; cross-sectional, public |
| **Population** | Last live birth, aged 12 months or less, of mothers with SIS only or no insurance at the interview: 40,413 mother–child dyads |
| **Comparison** | Affiliated to SIS during the pregnancy or not affiliated |
| **Outcomes** | Cumulative risk of death in the first month and by 12 months |
| **Estimand** | Average effect in the affiliated (ATT): risk ratio and risk difference |
| **Method** | Propensity score weights × survey weights; discrete-time (pooled logistic) hazard model; Rao–Wu bootstrap that follows the survey design |
| **Software** | R 4.6.0, with the package versions fixed by `renv` and the steps run by `targets` |
| **Time to reproduce** | About 10 minutes with the stored bootstrap replicates; about 1.5 hours if they are drawn again |

The methods, and the reasons and timing of the design decisions, are in the article and in its Supplementary Methods.

## Contents

| Path | Content |
|---|---|
| `run.R`, `_targets.R` | Command that runs the analysis, and the pipeline: which step depends on what |
| `R/` | Functions: `config` (constants and settings), `read_endes`, `build_data`, `estimation`, `mestimation`, `bootstrap`, `diagnostics`, `tables`, `figures` |
| `data_acquisition/` | List of the 91 source files with their SHA-256 checksums, and the script that obtains them from INEI |
| `docs/codebook.md` | Definition of every variable and content of every result file |
| `results/`, `figures/` | Aggregated results (CSV), bootstrap replicates and figures of the article |
| `scripts/compare_results.R` | Compares two folders of results, number by number |
| `tests/` | Unit tests, and a test of the whole pipeline with synthetic data |
| `renv.lock`, `DESCRIPTION`, `Dockerfile` | Versions of R and of the packages; container |

## Data

| | |
|---|---|
| **Source** | Instituto Nacional de Estadística e Informática (INEI), Peru: <https://proyectos.inei.gob.pe/microdatos/> |
| **Access** | Public, free and without registration. The survey files are anonymized |
| **In this repository** | No. INEI distributes the microdata; no file with individual records is included here |
| **Files used** | Six modules per round and the household module of 2012: 76 zip files (441 MB), 91 `.SAV` files (453 MB) |
| **Exact versions** | [`data_acquisition/endes_files.csv`](data_acquisition/endes_files.csv): address, date of download and SHA-256 of each file |
| **Variables** | [`docs/codebook.md`](docs/codebook.md) |

The script of step 2 downloads the files and puts them in `data/raw/<round>/<MODULE>.SAV`. It stops if a file differs from
the list, because INEI sometimes replaces its files; see [`data_acquisition/README.md`](data_acquisition/README.md).

## Requirements

- **R 4.6.0.** The packages are installed in step 1 with the versions of `renv.lock`. On Linux they also need the system
  libraries listed in the `Dockerfile`; on Windows, a package without a binary needs
  [Rtools](https://cran.r-project.org/bin/windows/Rtools/).
- **Computer.** 16 GB of memory and 2 GB of disk are enough. With less memory, reduce the number of processes (`SIS_WORKERS`).
- **Internet** for steps 1 and 2 only.

The analysis with the survey files was run on Windows 10 (4 cores, 32 GB of memory). The tests run on Ubuntu 24.04 and in Docker.
Not tested: macOS, and the analysis with the survey files on Linux or in Docker.

## Reproduce the analysis

From the root of the repository, in a terminal:

```
Rscript -e "renv::restore()"                         # 1. install the packages
Rscript data_acquisition/get_endes.R --download      # 2. obtain the survey files from INEI and check them
Rscript run.R --saved                                # 3. run the analysis with the stored bootstrap replicates
git diff --stat results/                             # 4. compare with the published results
```

Step 3 recomputes everything from the survey files except the bootstrap replicates, which are read from
`results/replicates/`. To draw them again as well, use this command instead:

```
Rscript run.R
```

| Run | Time | Computer |
|---|---|---|
| `run.R --saved` | About 10 minutes | 1 process |
| `run.R` | About 1.5 hours (about 9 hours of computation) | 6 processes, 4 cores |

**What to expect.** Step 4 shows no change in the estimates. On another operating system the last decimal digits can differ;
`scripts/compare_results.R` (below) ignores differences under 0.000001. As a quick check, `results/effects.csv` gives these risk ratios
for the primary analysis (`subset` 2010-2024, `window` 12):

| Outcome | `time` | RR (`rr`) | 95% CI (`rr_bc_lo`, `rr_bc_hi`) |
|---|---|---|---|
| Death in the first month | 1 | 0.49 | 0.30 to 0.93 |
| Death by 12 months | 12 | 0.77 | 0.50 to 1.27 |

To keep your results apart, set the environment variable `SIS_OUT` to another folder and compare the two:

```
Rscript scripts/compare_results.R my_run/results results
```

The other settings (folder of the data, number of replicates, number of processes) are described in
[`R/config.R`](R/config.R).

### With Docker

```
docker build -t sis-infant-mortality .
docker run --rm -v "$(pwd)/data:/project/data" -v "$(pwd)/my_run:/project/my_run" -e SIS_OUT=my_run sis-infant-mortality Rscript run.R --saved
```

### Random numbers

The seed is `SEED` in `R/config.R` (20261130 for the primary age window, plus 23 and 35 for the other two). The same seed gives
the same replicates with any number of processes.

### What is stored and when it runs again

`targets` stores each step in `_targets/` (not versioned) and repeats it only if something it depends on changes: a survey file,
the code of a function, a setting, or the version of R or of a package that determines the estimates (WeightIt, rms, survey,
surveybootstrap, cobalt). An interrupted bootstrap continues where it stopped. `targets::tar_visnetwork()` draws the steps
and their state; `targets::tar_destroy()` deletes everything stored.

The stored replicates are refused if the sample, the number of replicates or the seed are others. They are not checked against
changes in the estimation code: after such a change, draw them again with `Rscript run.R`.

## Tables and figures of the article

Files are in `results/` and `figures/`. The step is the name of the target in `_targets.R`.

| Article | File | Step |
|---|---|---|
| Table 1 | `table1.csv` | `table1` |
| Figure 1. Selection of the study population | `fig_flow.*` (counts: `flow.csv`) | `fig_flow` |
| Figure 2. Effects by period and age window | `fig_forest.*` (data: `forest_effects.csv`) | `fig_forest` |
| Figure 3. Cumulative mortality and effects by month of age | `fig_cumrisk.*` (data: `effects.csv`) | `fig_cumrisk` |
| Supplementary Table 1. Population by round | `by_round.csv`, `analysis_sets.csv`, `exposure_missing_by_year.csv` | `diagnostics`, `analysis_sets`, `missing` |
| Supplementary Table 2. Population by department | `table1.csv` | `table1` |
| Supplementary Tables 3–5. Effects by period and age window, types of interval, month of age | `effects.csv`, `analysis_sets.csv` | `effects`, `analysis_sets` |
| Supplementary Table 6. Definition of the variables | [`docs/codebook.md`](docs/codebook.md) | — |
| Supplementary Table 7. Weights, influence of deaths, E-values | `risks_crude_design_att.csv`, `weights_support.csv`, `sensitivity_weight_truncation.csv`, `influence.csv`, `evalues.csv` | `diagnostics`, `sensitivity`, `results` |
| Supplementary Table 8. Month of the interview and definition of the exposure | `sensitivity_interview_month.csv`, `sensitivity_exposure_at_interview.csv` | `sensitivity` |
| Supplementary Table 9. Deaths by month of age | `events_by_month.csv`, `km_weighted.csv` | `diagnostics` |
| Supplementary Table 10. Antenatal care and duration of the pregnancy | `pregnancy_descriptive.csv` | `diagnostics` |
| Supplementary Figures 1–3. Propensity scores, balance, distributions | `fig_support.*`, `fig_love.*`, `fig_ecdf.*` | same names |

## How the results were checked

- **Complete run.** On 17 December 2026 the analysis was run from the survey files with all the bootstrap replicates drawn
  again (2000 for the primary age window and 1000 for each of the other two). The replicates and the 35 result files were
  identical to the ones stored here.
- **Estimation code.** The weights and the sandwich variance were compared with those of WeightIt, and the derivatives with
  numerical ones; the differences are in `results/validation.csv`.
- **Tests.** After each change, GitHub Actions runs the unit tests and the whole pipeline with synthetic data, checks that a
  second run repeats no step, and that the stored replicates give the same results. They need no survey data:

```
Rscript tests/testthat.R          # functions
Rscript tests/test_pipeline.R     # whole pipeline
```

## Cite

Please cite the article and this code. Each release of the code is archived in Zenodo:

- Version 1.0.0, the one used in the article: <https://doi.org/10.5281/zenodo.25330585>
- All versions (always resolves to the latest): <https://doi.org/10.5281/zenodo.25330584>

The full reference is in [`CITATION.cff`](CITATION.cff) ("Cite this repository" on GitHub). Cite INEI as the source of
the ENDES microdata.

## Contributions

People who worked on the code:

| Name | Contribution |
|---|---|
| [Percy Soto-Becerra](https://orcid.org/0000-0001-5332-9254) | Author and maintainer of the R code |
| [Augusto Racchumí-Vela](https://orcid.org/0000-0001-7695-1978) | Data preparation |

The code was written with the assistance of Claude Code (Anthropic), and was reviewed and validated by the authors.

## Questions and errors

If a result cannot be reproduced, [open an issue](https://github.com/psotob91/sis-infant-mortality-peru/issues) with the step
that failed, the message and the output of `sessionInfo()`. Maintainer: [Percy Soto-Becerra](https://github.com/psotob91),
Escuela Nacional de Salud Pública (ENSAP), Ministerio de Salud del Perú.

## Licence

Code: [MIT](LICENSE). Results and figures: [CC BY 4.0](results/LICENSE.md). The ENDES microdata belong to INEI and are subject
to its conditions.
