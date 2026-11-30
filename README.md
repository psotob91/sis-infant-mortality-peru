# SIS affiliation and infant mortality in Peru (ENDES 2016–2022) — analysis code

Analysis code for the manuscript:

> Soto Becerra P, Espinola Sánchez M, Jumpa Santamaría M, Maguiña Quispe JL, Segundo Paredes J,
> Ugarte Ubilluz O. *Impact of Comprehensive Health Insurance affiliation on neonatal and 12-month
> mortality in Peruvian children: an analysis of the Demographic and Family Health Survey (ENDES)
> 2016–2022.* Manuscript in preparation.

The study estimates the effect of affiliation to Peru's Comprehensive Health Insurance
(*Seguro Integral de Salud*, SIS) — compared with having no health insurance — on the cumulative
risk of death during the first 12 months of life, using inverse probability of treatment weighting
(IPTW, average treatment effect on the treated) and a weighted pooled logistic (discrete-time
hazard) model, with the ENDES complex survey design.

**The journal version of the manuscript is not available yet because the manuscript is under
peer review.** This page will be updated with the reference once it is published.

## Status

The scripts in this repository are published **exactly as they were run for the 2024 version of
the manuscript, without modification** (see `CHECKSUMS.sha256`); release
[`v1.0.0`](https://github.com/psotob91/sis-mortalidad-infantil/releases/tag/v1.0.0) freezes the
code that supports the submitted manuscript. A full computational replication and code review are
in progress; corrections, if any, will be released as new tagged versions of this repository rather
than by editing the files in place.

## Usage

You can either download a zip file containing the directory, or you can clone it by using

```
git clone https://github.com/psotob91/sis-mortalidad-infantil
```

In either case, you can then use the `dhs_impact_insur_infant_mortal.Rproj` file to open an
RStudio session in the directory you have just downloaded. Place the ENDES microdata in
`Data/Raw/<year>/` (see [Data](#data)) and render the Quarto files in the order given below, or
run them chunk by chunk.

## Repository contents

| Path | Content |
|---|---|
| `Source/process_data_*.R` | One function per ENDES module (RECH0, RECH1, RECH4, REC0111, REC21, REC41, REC42, RE516171, REC91): reads the `.SAV` file of a given year, selects variables and writes a tidy `.rds`. |
| `0_Import_Data.qmd` | Runs the module functions for 2016–2022, merges the modules, builds exposure, outcome, covariates and pooled survey weights; writes `Data/Tidy/datos_final.rds`. |
| `1_analisis.qmd` | Descriptive analysis: Table 1 and crude outcomes (`Tables/Tabla1.docx`, `Tables/Tabla_outcomes_crudos.docx`). |
| `2_analisis_inf_causal_alternative.qmd` | Propensity score (WeightIt), covariate balance (cobalt), IPW pooled logistic hazard model, risks, risk ratios and risk differences at months 1–12, survey bootstrap; writes `Tables/Tabla_Effectos_*.docx` and `Figures/*.png`. |
| `Tables/`, `Figures/` | Output tables and figures produced by the scripts above and reported in the manuscript. |
| `R/extract_results.R`, `results/` | Added in 2026: transcribes the cells of `Tables/*.docx` to CSV so the Quarto manuscript reads numbers programmatically. It does not re-run any analysis. |

### Order of execution

```
Source/*.R  ->  0_Import_Data.qmd  ->  1_analisis.qmd  ->  2_analisis_inf_causal_alternative.qmd
```

`0_Import_Data.qmd` has `eval: false` in its header (it was run chunk by chunk). Paths are
built with `here::here()` relative to the project root (`dhs_impact_insur_infant_mortal.Rproj`).

## Data

The analysis uses the public microdata of the *Encuesta Demográfica y de Salud Familiar* (ENDES)
2016–2022, published by the Instituto Nacional de Estadística e Informática (INEI) of Peru at
<https://proyectos.inei.gob.pe/microdatos/>. Microdata are **not** redistributed here. To run
the code, download the ENDES modules listed above for each year and place the `.SAV` files in
`Data/Raw/<year>/`.

## Software

R with Quarto. Packages (loaded through `pacman::p_load`): tidyverse, here, rio, janitor,
labelled, furrr, survey, srvyr, WeightIt, cobalt, rms, splines, splitstackshape,
surveybootstrap, boot, marginaleffects, sandwich, gt, gtsummary, flextable, patchwork,
summarytools, Hmisc, tictoc. Package versions were not recorded for the 2024 run; a locked
environment will accompany the replication release.

## Not included

Scripts in the original project folder that belong to other studies (maternal health service
use, anemia) or to earlier, superseded versions of this analysis are not part of this repository.

## Contributions

| Name | Affiliation | Role |
|---|---|---|
| [Percy Soto Becerra](https://github.com/psotob91) | Escuela Nacional de Salud Pública (ENSAP), Ministerio de Salud del Perú | Author/maintainer and creator of R code |

## Licence

Code: MIT. Tables and figures: CC BY 4.0. ENDES microdata: terms of use of INEI.
