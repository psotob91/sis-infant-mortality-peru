# SIS affiliation during pregnancy and infant mortality in Peru (ENDES 2010–2024)

R code, aggregated results and figures of the study:

> Soto Becerra P, Espinola Sánchez M, Jumpa Santamaría M, Maguiña Quispe JL, Segundo Paredes J, Ugarte Ubilluz O.
> *Affiliation to Peru's subsidized Comprehensive Health Insurance (SIS) during pregnancy and neonatal and infant
> mortality: a propensity score-weighted analysis of national surveys, 2010–2024.* Manuscript under review.

The study estimates the effect of maternal affiliation to the *Seguro Integral de Salud* (SIS) during pregnancy, compared with
non-affiliation, on the cumulative risk of death in the first 12 months of life, in the affiliated (ATT). It uses the last live
birth of mothers with SIS only or no insurance at the interview, propensity score weighting combined with the survey weights, a
discrete-time (pooled logistic) hazard model, and a Rao–Wu bootstrap that follows the design of the survey. The methods, and
the reasons and timing of the design decisions, are in the article and in its Supplementary Methods.

## Contents

| Path | Content |
|---|---|
| `_targets.R`, `run.R` | Pipeline and the command that runs it |
| `R/` | Functions: `config` (constants and settings), `read_endes`, `build_data`, `estimation`, `mestimation`, `bootstrap`, `diagnostics`, `tables`, `figures` |
| `data_acquisition/` | List of the 91 source files with SHA-256 checksums, and the script that obtains them from INEI |
| `docs/codebook.md` | Definition of the variables and of every result file |
| `results/`, `figures/` | Aggregated results (CSV), bootstrap replicates and figures of the article |
| `tests/` | Unit tests and a test of the whole pipeline with synthetic data |
| `renv.lock`, `Dockerfile` | Versions of R and the packages |

No microdata or individual-level file is included.

## Reproduce the analysis

Requirements: R 4.6.0, about 16 GB of memory and 2 GB of disk. From the root of the repository:

```
Rscript -e "renv::restore()"                              # 1. packages, with the versions of renv.lock
Rscript data_acquisition/get_endes.R --download           # 2. source files from INEI, checked
Rscript run.R --saved                                     # 3. analysis with the stored bootstrap replicates (minutes)
```

On Linux, the packages also need the system libraries listed in the `Dockerfile`.

Step 3 recomputes everything from the source files except the bootstrap, whose replicates are read from `results/replicates/`.
To draw the replicates as well (about 2 hours on 7 cores; the same seed gives the same replicates with any number of cores):

```
Rscript run.R
```

Results are written to `results/` and `figures/`, so `git diff results/` shows any difference. To keep them apart, set the
environment variable `SIS_OUT` to another folder and compare:

```
Rscript scripts/compare_results.R my_run/results results
```

The other settings (folder of the data, number of replicates, number of processes) are environment variables described in
[`R/config.R`](R/config.R).

### What is stored and when it runs again

The pipeline uses [targets](https://docs.ropensci.org/targets/). Each step is stored in `_targets/` (not versioned) and runs
again only if something it depends on changes:

- the contents of a source file or of the inventory;
- the code of a function that the step uses, or a setting;
- the version of R or of a package that determines the estimates (WeightIt, rms, survey, surveybootstrap, cobalt).

The bootstrap is stored in batches of 50 replicates, so an interrupted run continues where it stopped. The stored replicates
carry a fingerprint of the sample: they are refused if the data, the number of replicates or the seed are others. They are not
checked against changes in the estimation code: after such a change, draw them again with `Rscript run.R`.
`targets::tar_outdated()` lists the steps that are out of date, and `targets::tar_destroy()` deletes everything stored.

### Docker

```
docker build -t sis-infant-mortality .
docker run --rm -v "$(pwd)/data:/project/data" -v "$(pwd)/my_run:/project/my_run" -e SIS_OUT=my_run sis-infant-mortality Rscript run.R --saved
```

### Tests

```
Rscript tests/testthat.R          # functions
Rscript tests/test_pipeline.R     # whole pipeline with synthetic data
```

Both run without microdata, also on GitHub Actions after each change.

## Cite

Use the "Cite this repository" button of GitHub or [`CITATION.cff`](CITATION.cff).

## Licence

Code: [MIT](LICENSE). Results and figures: [CC BY 4.0](results/LICENSE.md). The ENDES microdata belong to INEI and are subject to
its conditions.

## Contact

[Percy Soto Becerra](https://github.com/psotob91), Escuela Nacional de Salud Pública (ENSAP), Ministerio de Salud del Perú.
