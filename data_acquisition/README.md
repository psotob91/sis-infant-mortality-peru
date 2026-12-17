# Data

The analysis reads six modules of each round (2010–2024) of the *Encuesta Demográfica y de Salud Familiar* (ENDES),
and the household module of 2012, published as SPSS files by the Instituto Nacional de Estadística e Informática (INEI)
of Peru at <https://proyectos.inei.gob.pe/microdatos/>. The microdata are not stored in this repository.
`endes_files.csv` lists the 91 files, with the INEI codes, the address, the size, the date of download and the SHA-256 of
each zip, and the SHA-256 of each `.SAV` file.

## Get the files

From the root of the repository:

```
Rscript data_acquisition/get_endes.R --download
```

The script downloads the zip files from INEI to `data/zips/`, checks them, and writes `data/raw/<round>/<MODULE>.SAV`. If
the zip files are already on disk, use `--zips <folder>`; they are found by name, in any sub-folder. Files that are in place
are not downloaded or extracted again.

The script and the pipeline stop when a file differs from the inventory. INEI sometimes republishes its files: review the
change before updating the SHA-256.

## Modules

| File | Content | INEI module 2010–2019 | INEI module 2020–2024 |
|---|---|---|---|
| REC0111 | Women: basic data, survey design and weights | 66 | 1631 |
| REC21 | Birth history | 67 | 1632 |
| REC41 | Pregnancy, delivery and antenatal care | 69 | 1633 |
| REC94 | Pregnancy and delivery, questions specific to Peru (S413) | 69 | 1633 |
| REC42 | Health insurance | 70 | 1634 |
| RE516171 | Marriage, fertility preferences, work | 71 | 1635 |
| RECH23 (2012) | Dwelling and household assets | 65 | — |

The variables used are described in [`docs/codebook.md`](../docs/codebook.md).
