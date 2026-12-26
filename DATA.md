# Data sources

For an exact replication, use the complete data directory from the course package. The source list gives the required path and SHA-256 for each input. The historical reference files and corrected minimum wage schedules are needed even when the survey downloads are available.

- United States, 1979–2024. Use the [NBER CPS Merged Outgoing Rotation Groups](https://www.nber.org/research/data/current-population-survey-cps-merged-outgoing-rotation-group-earnings-data) annual Stata files. The benchmark also requires the Cengiz et al. (2019) replication inputs and published comparison files in data/reference/regression_eq1.
- Canada, 2006–2024. Obtain the monthly [Labour Force Survey PUMF](https://www150.statcan.gc.ca/n1/pub/71m0001x/71m0001x2021001-eng.htm). The 2005 files from Borealis are used to classify events. See sources.csv for the monthly links.
- Minimum wages. The Canadian schedules use ESDC and provincial rates. The US schedules use Vaghul and Zipperer, EPI and state rates. Use the corrected schedules and audit files from the course package.
- US prices and employment. Use the BLS CPI-U-RS all-items workbook and the quarterly QCEW totals in the course package.
- Canadian CPI and provincial GDP. Adapted from Statistics Canada, tables [18-10-0004-01](https://doi.org/10.25318/1810000401-eng) and [36-10-0711-01](https://doi.org/10.25318/3610071101-eng), 2006–2025. This does not constitute an endorsement by Statistics Canada of this product. [Statistics Canada Open Licence](https://www.statcan.gc.ca/en/terms-conditions/open-licence).
- US real GDP. Source: U.S. Bureau of Economic Analysis, SAGDP1, 2006–2025. [Reuse terms](https://www.bea.gov/help/faq/145).

The three aggregate CSVs are in data/interim/supplementary in the ZIP. The analysis uses 2006–2024. The [full GitHub release](https://github.com/changyiru0323/canada-us-minimum-wage-replication/releases/tag/replication-2026-12-26) contains the complete data directory, including the survey and author reference inputs. The release includes `data/SOURCES_AND_LICENSES.md` and `data/source_manifest.csv` for attribution and provenance.
