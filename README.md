# Minimum Wages and the Distribution of Employment in Canada and the United States

The study estimates M1–M5 separately for Canada and the United States in 2006–2024. The US benchmark covers 1979–2016. Canadian observations from 2005 identify policy events.

## Run the analysis

Use 64-bit R 4.4 or later in a UTF-8 locale. Allow 10 GB for inputs and 20 GB for working files. Copy the complete course data directory beside `code/` and keep the relative paths in `code/validation/inputs.csv`. See [Data sources](DATA.md) for access details.

```sh
Rscript --vanilla code/replicate.R
```

The script installs missing packages from CRAN into a project library. Installation may require internet access, system libraries and a compiler. The tested package versions are listed in `code/validation/versions.csv`. Each run checks the input hashes and the historical US estimates before estimating the extensions.

The paper and appendix are in `output/<run>/final_paper/`. For local PDFs, use XeLaTeX with fontspec, amsmath, booktabs, graphicx and hyperref. Otherwise compile the two Overleaf archives with XeLaTeX. Check `validation/completion.json`, `validation/M1_M5_checks.csv` and `validation/version_comparison.csv` in the run directory. The figures are in `illustrate/<run>/`.

[Public_Replication.zip](Public_Replication.zip) includes the code, manuscript template, numerical checks and three public aggregate series. The course package supplies the survey and reference files.
