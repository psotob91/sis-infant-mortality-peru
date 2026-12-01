# SIS affiliation and infant mortality in Peru (ENDES 2016–2022)

R code for the study:

> Soto Becerra P, Espinola Sánchez M, Jumpa Santamaría M, Maguiña Quispe JL, Segundo Paredes J,
> Ugarte Ubilluz O. *Comprehensive Health Insurance (SIS) affiliation and neonatal and infant
> mortality in Peru: an inverse probability weighted analysis of the Demographic and Family Health
> Survey, 2016–2022.*

The study estimates the effect of affiliation to Peru's Comprehensive Health Insurance
(*Seguro Integral de Salud*, SIS), compared with having no health insurance, on the cumulative
risk of death during the first 12 months of life. It uses inverse probability of treatment
weighting and a weighted discrete-time (pooled logistic) hazard model, taking into account the
complex survey design of the ENDES.

**The journal version of the manuscript is not available yet because the manuscript is under
review.**

## Usage

You can either download a zip file containing the directory, or you can clone it by using

```
git clone https://github.com/psotob91/sis-infant-mortality-peru
```

In either case, you can then use the `dhs_impact_insur_infant_mortal.Rproj` file to open an
RStudio session in the directory you have just downloaded. After placing the ENDES data in
`Data/Raw/<year>/` (see [Data](#data)), run the files in this order:

1. `0_Import_Data.qmd`: reads the ENDES modules for each year (using the functions in
   `Source/`), merges them and creates the analysis variables and survey weights.
2. `1_analisis.qmd`: descriptive analysis (Table 1).
3. `2_analisis_inf_causal_alternative.qmd`: propensity scores, covariate balance, and estimated
   risks, risk ratios and risk differences by month of age.

Tables and figures are saved in `Tables/` and `Figures/`.

## Data

The analysis uses the public microdata of the *Encuesta Demográfica y de Salud Familiar* (ENDES)
2016–2022, published by the Instituto Nacional de Estadística e Informática (INEI) of Peru at
<https://proyectos.inei.gob.pe/microdatos/>. The data are not included in this repository.

## Versions

[`v1.0.0`](https://github.com/psotob91/sis-infant-mortality-peru/releases/tag/v1.0.0) contains the
code used for the submitted manuscript. Any later corrections will be published as new versions.

[`v2.0.0`](https://github.com/psotob91/sis-infant-mortality-peru/releases/tag/v2.0.0) contains the
corrected analysis in [`analysis_v2/`](analysis_v2/) (results in [`results_v2/`](results_v2/)): children aged
12 months or less at the interview, ENDES 2016–2022, multiple imputation of the missing covariates with a
design-based bootstrap, and sensitivity analyses (complete cases; interviews before Emergency Decree
017-2019). The code of `v1.0.0` is kept unchanged in the repository root; every difference is explained in
`analysis_v2/report_v1_vs_v2.qmd`.

## Contributions

| Name | Affiliation | Role |
|---|---|---|
| [Percy Soto Becerra](https://github.com/psotob91) | Escuela Nacional de Salud Pública (ENSAP), Ministerio de Salud del Perú | Author/maintainer and creator of R code |

## Licence

MIT
