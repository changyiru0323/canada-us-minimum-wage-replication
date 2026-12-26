# Minimum Wages and the Distribution of Employment in Canada and the United States

The study estimates M1–M5 separately for Canada and the United States in 2006–2024. The US benchmark covers 1979–2016. Canadian observations from 2005 identify policy events.

## Run the analysis

Use 64-bit R 4.4 or later in a UTF-8 locale. Allow 10 GB for inputs and 20 GB for working files. From a fresh clone, run the following commands with Python 3.11 or later. The downloader retrieves all four assets from the [full release](https://github.com/changyiru0323/canada-us-minimum-wage-replication/releases/tag/replication-2026-12-26), verifies their SHA-256 hashes, and checks all 350 inputs before creating `replication/`. See [Data sources](DATA.md) for access details.

```sh
python3 download.py
cp replicate.R replication/code/replicate.R
cd replication
Rscript --vanilla code/replicate.R --analysis-only
```

The copy step selects the checked-out script after the downloader verifies the original release. Install R.utils for compressed survey data. The script installs other missing packages from CRAN into a project library. Installation may require internet access, system libraries and a compiler. The tested package versions are listed in `code/validation/versions.csv`. Each run checks the input hashes and the historical US estimates before estimating the extensions.

The analysis writes processed data, estimates and tables to `output/<run>/data/`, `models/`, `tables/` and `proposal/appendix/tables/`. Omit `--analysis-only` to also build the manuscripts locally. Check `validation/completion.json`, `validation/M1_M5_checks.csv` and `validation/version_comparison.csv` in the run directory. The figures are in `illustrate/<run>/`.

[Public_Replication.zip](Public_Replication.zip) includes the code, manuscript template, numerical checks and three public aggregate series. The full release includes the survey and reference files.

## GitHub Actions

Run [Replicate data, models, tables and figures](https://github.com/changyiru0323/canada-us-minimum-wage-replication/actions/workflows/replicate.yml) on the default branch. The workflow checks 350 inputs, the historical benchmark, 80 model contrasts, 147 figure files and all descriptive table pages in three formats. It skips manuscript generation. The `processed-data` artifact contains derived datasets. The `replication-results` artifact contains models, tables, figures, logs and validation reports.
