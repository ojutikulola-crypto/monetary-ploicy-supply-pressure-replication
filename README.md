# Replication Materials: Monetary Policy Under Supply Pressure

**Project:** *Should Monetary Policy Accommodate Cost-Push Inflation? Evidence from U.S. Supply Pressures and Monetary Tightening*

**Author:** Adelola Ojutiku

**Version:** 1.0.0

This repository contains the replication code and selected generated outputs for an empirical study of whether the effects of contractionary U.S. monetary-policy surprises differ when global supply-chain pressures are elevated.

## Research question

The analysis asks whether the inflation and real-activity effects of an externally identified monetary-policy tightening depend on the degree of supply pressure prevailing before the policy shock.

The baseline design estimates state-dependent local projections for:

- Core PCE inflation;
- industrial production; and
- the unemployment rate.

The high-supply-pressure state is defined using the one-month lag of the Federal Reserve Bank of New York Global Supply Chain Pressure Index (GSCPI). The baseline threshold is the 75th percentile of lagged GSCPI within the monetary-policy shock estimation window. The monetary-policy treatment is a monthly aggregation of the high-frequency surprise measure from Bolhuis, Das, and Yao (2024), normalized so that one unit corresponds to a 25-basis-point contractionary surprise.

## Repository structure

```text
.
├── README.md
├── CITATION.cff
├── LICENSE
├── DATA_LICENSE.md
├── references.bib
├── .gitignore
├── code/
│   └── replication.R
├── data/
│   ├── README.md
│   └── raw/
│       └── .gitkeep
├── output/
│   ├── figures/
│   │   ├── figure_gscpi.pdf
│   │   ├── figure_mp_shocks.pdf
│   │   ├── figure_irf_core.pdf
│   │   ├── figure_irf_ip.pdf
│   │   └── figure_irf_unemployment.pdf
│   └── tables/
│       ├── table3_main_results.tex
│       ├── table4_difference_tests.tex
│       ├── table5_activity_cost.tex
│       └── table6_robustness.tex
├── docs/
│   ├── CODEBOOK.md
│   ├── REPLICATION_GUIDE.md
│   ├── REPRODUCIBILITY_CHECKLIST.md
│   ├── NIW_EVIDENCE_GUIDE.md
│   ├── NIW_EXHIBIT_COVER_TEMPLATE.md
│   └── RELEASE_NOTES_v1.0.0.md
└── paper/
    └── LATEX_INTEGRATION.md
```

## Software requirements

The analysis is written in R. The main script uses the following packages:

- `tidyverse`
- `quantmod`
- `lubridate`
- `readxl`
- `janitor`
- `sandwich`
- `broom`
- `knitr`
- `kableExtra`

The script checks for missing packages and installs them from CRAN if necessary. For a fully archival replication package, users may additionally create an `renv.lock` file after a successful run.

## Data sources

The script downloads the FRED series directly and requires two external input files to be placed in `data/raw/`.

1. **Global Supply Chain Pressure Index (GSCPI)**  
   Federal Reserve Bank of New York.  
   https://www.newyorkfed.org/research/policy/gscpi

2. **High-frequency monetary-policy surprises**  
   Bolhuis, Marijn A., Sonali Das, and Bella Yao (2024), *A New Dataset of High-Frequency Monetary Policy Shocks*, IMF Working Paper 24/224.  
   Author data page: https://sites.google.com/site/mabolhuis/data  
   Paper: https://www.imf.org/en/publications/wp/issues/2024/10/11/a-new-dataset-of-high-frequency-monetary-policy-shocks-556255

3. **FRED macroeconomic series**
   - Core PCE Price Index: `PCEPILFE`
   - Headline PCE Price Index: `PCEPI`
   - Industrial Production: `INDPRO`
   - Unemployment Rate: `UNRATE`
   - Real PCE: `PCEC96`
   - Effective Federal Funds Rate: `FEDFUNDS`
   - Import Price Index: `IR`
   - WTI Crude Oil Price: `DCOILWTICO`

See [`data/README.md`](data/README.md) for exact file names and preparation instructions.

## Running the replication

From the repository root:

```bash
Rscript code/replication.R
```

Alternatively, open the project folder in RStudio, set the working directory to the repository root, and run `code/replication.R`.

The script will create or update:

- `output/figures/`
- `output/tables/`
- `output/data/`
- `output/sessionInfo.txt`

## Baseline empirical specification

For each horizon from 0 through 36 months, the code estimates a state-dependent local projection in which a 25-basis-point monetary-policy surprise is interacted with the lagged high-supply-pressure indicator. Controls include lagged Core PCE inflation, industrial-production growth, unemployment, the effective federal funds rate, oil-price inflation, import-price inflation, and four lags of the monetary-policy shock. Inference uses Newey-West HAC standard errors.

The script also runs robustness checks using:

- 70th- and 80th-percentile supply-pressure thresholds;
- a continuous standardized GSCPI interaction;
- exclusion of March 2020–December 2021 shock-origin months;
- exclusion of December 2007–June 2009 shock-origin months;
- headline PCE inflation;
- a monetary-policy series excluding emergency announcements; and
- real PCE as an alternative real-activity outcome.

## Bundled outputs

The repository includes the current principal figures and Tables 3–6 so that readers can inspect the main results without rerunning the code. Tables 1–2 and the appendix tables are generated automatically by the script once the complete input data are available.

Because FRED series can be revised over time, a future run that downloads current FRED observations may differ slightly from the bundled results. The script saves the cleaned monthly analysis dataset and `sessionInfo()` output after each run to improve auditability.

## Reproducibility and data licensing

The source datasets remain subject to their original providers' terms. Raw external data are intentionally not bundled in this public-ready package. See [`DATA_LICENSE.md`](DATA_LICENSE.md).

## Citation

A machine-readable [`CITATION.cff`](CITATION.cff) is included. After the repository is published on GitHub, the repository landing page should expose GitHub's **Cite this repository** interface.

## License

The replication code and original repository documentation are released under the MIT License. This license does **not** apply to external datasets or third-party materials.

## Contact

For questions about the replication package, add a public contact email here before publication, or omit this section if you prefer not to publish an email address.
