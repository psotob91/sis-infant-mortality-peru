# Codebook

Unit of analysis: the last live birth of each woman (REC41, `midx` = 1) and the mother.

## Analysis variables

| Variable | Definition | ENDES source |
|---|---|---|
| `tto` (exposure) | 1 = the mother was affiliated to SIS during the pregnancy; 0 = she was not | S413 (REC94), asked about the last birth |
| `insurance` | Insurance at the interview: SIS only, none, other, missing. The analysis includes "SIS only" and "None" | V481, V481D–V481H, V481X (REC42) |
| `dead`, `age_death_m` | Death of the child and age at death in completed months | B5, B7 (REC21) |
| `age_m` | Age of the child at the interview in completed months: V008 − B3 (century-month codes) | V008 (REC0111), B3 (REC21) |
| `window` | Narrowest age window that contains the child: 12, 23 or 35 months | `age_m` |
| `age` | Age of the mother (years) | V012 |
| `region` | Department (24 departments and Callao) | V024 |
| `urban` | 1 = urban area | V025 |
| `educ` | Education of the mother: none, primary, secondary, higher | V106 |
| `working` | 1 = worked in the last 12 months | V731 (RE516171) |
| `tongue` | Mother tongue: Spanish, Quechua, Aymara or other native language. The code list changed in 2017 | V131 |
| `wealth_rank` | Weighted percentile (0–1) of the household wealth score within the round | V191 (REC0111); RECH23 for the truncated scores of 2012 |
| `wealth_q` | Wealth quintile published by INEI (descriptive only) | V190 |
| `marital` | Currently, formerly or never in union | V502 (RE516171) |
| `year` | Survey round | — |
| `multiple` | 1 = multiple birth | B0 |
| `parity_cat` | Birth order: 1, 2, 3, 4 or more | BORD |
| `male` | 1 = boy | B4 |
| `psu` | Primary sampling unit: round and V021 | V021 |
| `strata` | Stratum: round, department and area until 2017; round and V022 from 2018 | V022, V024, V025 |
| `wt_v005` | Survey weight: V005 / 1,000,000 | V005 |
| `regime` | SIS eligibility regime: rounds 2010–2014 or 2015–2024 | — |

Descriptive variables: M13 (month of the first antenatal visit) and M14 (number of visits) in REC41; Q220A (duration of the
pregnancy in months, rounds 2018–2024) in REC21.

Two points of the source files matter for anyone who reuses them:

- **Wealth score of 2012.** The published score is truncated: values below −99,999 are stored as missing, all of them in the
  poorest quintile. `recompute_wealth_2012()` orders these households with an asset score computed from RECH23. The other
  households keep the published score.
- **Question S413 in 2020–2021.** It was not asked in the telephone interviews. These children are excluded.

## Results

Every file in `results/` is written by the pipeline. In the files, `0` and `1` at the end of a name are the group without and
with SIS during pregnancy. Suffixes of the limits: `_bc` bias-corrected percentile (the interval of the article), `_pct`
percentile, `_mest` M-estimation (sandwich).

**Units of the risks and risk differences.** They are per 1000 live births in `by_round.csv`, `risks_crude_design_att.csv`,
`forest_effects.csv`, `table2_effects.csv` and `tableS1_effects.csv`. They are proportions in all the other files, including
`effects.csv` and `replicates/`.

| File | Content |
|---|---|
| `table1.csv`, `crude_outcomes.csv` | Characteristics, unadjusted outcomes and observation time by group |
| `effects.csv` | Risks, RR and RD at months 1–12, by set of rounds (`subset`) and age window (`window`). Risks and RD as proportions |
| `table2_effects.csv`, `tableS1_effects.csv` | The same estimates formatted for the tables, per 1000 live births |
| `forest_effects.csv`, `events_by_group.csv` | Data of the forest plot |
| `heterogeneity_regimes.csv` | Ratio of risk ratios, rounds 2015–2024 over 2010–2014 |
| `analysis_sets.csv` | Size, events, person-months and effective sample size of each set |
| `flow.csv` | Selection flow by round and age window |
| `exposure_missing_by_year.csv`, `missing_by_year.csv`, `missing_ps_covariates.csv` | Missing data |
| `wealth_2012_recomputed.csv`, `wealth_truncated_2012.csv` | Agreement of the recomputed wealth score of 2012 and number of children concerned |
| `balance_primary.csv`, `positivity_balance.csv`, `weights_support.csv` | Covariate balance, weights and overlap |
| `by_round.csv`, `risks_crude_design_att.csv`, `events_by_month.csv`, `km_weighted.csv` | Risks by round, by type of weight and by month |
| `influence.csv` | Estimates without the one or two deaths with the largest weight |
| `sensitivity_*.csv` | Month of the interview, truncation of weights, clusters repeated between rounds, insurance at the interview as the exposure |
| `evalues.csv` | E-values |
| `exposure_pregnancy_by_interview.csv` | SIS during pregnancy by insurance at the interview |
| `pregnancy_descriptive.csv` | Antenatal care and duration of the pregnancy by group |
| `dates_interview_birth.csv`, `births_before_direct_enrolment.csv` | Dates of interview and birth |
| `bootstrap_info.csv`, `replicates/` | Description of the bootstrap; risks of every replicate, with the fingerprint of the sample they come from |
| `validation.csv`, `software_versions.csv` | Checks of the estimation code; versions of R and the packages |
