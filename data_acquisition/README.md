# Rebuilding the input data (ENDES 2016–2022)

The analysis reads nine SPSS modules per year from the Peruvian Demographic and
Family Health Survey (ENDES), published by INEI on its microdata portal
(<https://proyectos.inei.gob.pe/microdatos/>). Microdata are never stored in this
repository; this folder lets anyone rebuild them from the original INEI zips and
check them byte by byte.

| File | Purpose |
|---|---|
| `endes_files.csv` | One row per year × .SAV file: INEI survey and module code, zip name, download URL, pinned zip `sha256` (with download date) and pinned `.SAV` `sha256`. |
| `download_endes.R` | Locates each zip (local copy or INEI URL), verifies its sha256, extracts the `.SAV` files to `<work_dir>/<year>/<MODULE>.SAV`. Idempotent. |
| `compare_with_received.R` | Read-only comparison of the rebuilt `.SAV` files with another copy (sha256, rows, columns, variable names and labels, cell differences). |
| `paths.example.yaml` | Template for the git-ignored `paths.local.yaml`. |

## Modules used

| .SAV | INEI module 2016–2019 | INEI module 2020–2022 |
|---|---|---|
| RECH0, RECH1, RECH4 | 64 (household) | 1629 |
| REC0111, REC91 | 66 (women: basic data) | 1631 |
| REC21 | 67 (birth history) | 1632 |
| REC41 | 69 (pregnancy, delivery) | 1633 |
| REC42 | 70 (immunization and health) | 1634 |
| RE516171 | 71 (nuptiality, fertility) | 1635 |

Survey codes: 2016 = 548, 2017 = 605, 2018 = 638, 2019 = 691, 2020 = 739,
2021 = 760, 2022 = 786. URL pattern:
`https://proyectos.inei.gob.pe/iinei/srienaho/descarga/SPSS/<survey>-Modulo<module>.zip`.

## How to rebuild

From the repository root, with R ≥ 4.1 and the packages `yaml`, `openssl`
(and `curl` to download):

1. Copy `data_acquisition/paths.example.yaml` to `data_acquisition/paths.local.yaml`.
   Set `vault` to a folder that already holds the INEI zips (any layout; zips are
   found by file name), or leave it out to download. Set `work_dir: "Data/Raw"` to
   feed `Source/process_data_*.R` directly.
2. Run

   ```sh
   Rscript data_acquisition/download_endes.R            # local copy only
   Rscript data_acquisition/download_endes.R --download # fetch missing zips from INEI
   ```

   The script stops if a zip or `.SAV` does not match the pinned sha256: INEI
   sometimes republishes files. Inspect the change before accepting it.
3. Render `0_Import_Data.qmd`.

## Known gaps (as of 2026-11-30)

- The zips for module 71 / 1635 (`RE516171`) are not pinned yet: their
  `zip_sha256` and `sav_sha256` are empty. Running with
  `--download --allow-unpinned` fetches them and reports the observed hash.
- The INEI portal's survey listing (`Consulta_por_Encuesta.asp`) returned
  HTTP 500 on 2026-11-30, and the server throttles bursts of requests; the
  direct download URLs above worked. The script pauses between downloads.
