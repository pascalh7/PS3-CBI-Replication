# Replication: Acemoglu, Johnson, Querubín and Robinson (2008)

Partial replication of "When Does Policy Reform Work? The Case of Central Bank Independence",
*Brookings Papers on Economic Activity*, Spring 2008, 351–418.
Course: Empirical Methods, HS 2026, Problem Set 3.

## How to run

Requires R >= 4.6 (developed with R 4.6.1/4.6.2; package versions in `renv.lock`).

1. Open `PS3-CBI-Replication.Rproj` in RStudio.
2. Run `renv::restore()` to install the package versions in `renv.lock`.
3. Run `main.R`. It executes `R/functions.R` and all scripts in `scripts/` in order (01 to 07)
   and writes every table and figure to `output/` (created automatically, not committed).
   Runtime: about one minute; the wild cluster bootstrap in `05_validity.R` takes most of it.

## Folder structure

```
├── README.md
├── main.R                     runs 01–07, prints sessionInfo()
├── PS3-CBI-Replication.Rproj
├── R/functions.R              helper functions (FE regression with Stata-style SE,
│                              long-run effects, Wald tests, table export)
├── scripts/                   01_import.R … 07_compare.R
├── data/
│   ├── policyreformbpea.dta   authors' dataset, unchanged
│   └── paper_values.csv       published values of Tables 1 and 2 for the comparison
├── renv.lock, renv/           package versions (renv)
└── output/                    created by main.R (not in the repository)
```

## Scripts and outputs

| Script | What it does | Produces (in `output/`) | Report |
|---|---|---|---|
| `01_import.R` | Reads the authors' dataset; builds `panel` (52 countries × 34 years) and `panel_cbi` (40 reform countries) | objects in memory | – |
| `02_checks.R` | 13 consistency checks (groups 8/25/19, treated countries, interactions, cutoffs); descriptive statistics | `tables/desc_stats.csv`, `checks_log.txt` | Data |
| `03_main_result.R` | Tables 1 and 2, all six columns: TWFE with country and year FE, SE clustered by country, long-run effects, equality tests | `tables/table1.csv/.tex`, `tables/table2.csv/.tex`, `models.rds` | Main Result, Table 2 |
| `04_figures.R` | Figure 3 (countries by average executive constraints) and Figure B2 (medium-constraint countries around the reform) | `figures/fig3.pdf`, `figures/figB2.pdf` (+ chart data as CSV) | Main Result, Figures 3 and B2 |
| `05_validity.R` | Table 6 (five-year lead), OVB decomposition, Nickell bias, without Qatar, leave-one-country-out, wild cluster bootstrap (seed set) | `validity/*.csv`, `validity/validity_loo.pdf` | Critical Evaluation |
| `06_extension.R` | Event study by group (Sun–Abraham, never-treated as controls) vs. TWFE event study; sensitivity to group cutoffs (± 0.75 / 1 / 1.25 SD) | `extension/ext_eventstudy.csv/.pdf`, `extension/ext_eventstudy_tests.csv`, `extension/ext_cutoffs.csv` | Extension, Table E1 |
| `07_compare.R` | Compares all 132 numbers of Tables 1 and 2 with `data/paper_values.csv` (traffic light: green ≤ 0.001) | `tables/comparison.csv/.tex` | Main Result |

## Main assumptions and deviations from the original

- Data: the authors' file is used unchanged, including the precomputed lags and leads.
  Inflation is normalized as π/(1+|π|) in the data (the paper writes π/(1+π)); the two differ only in the 26 deflation years, noticeably (> 0.0001) in 16 of them.
- Standard errors: Stata CR1 with all fixed-effect parameters counted (`fixest::ssc(K.fixef = "full")`);
  t and F tests with G − 1 degrees of freedom (51 in the full sample, 39 in the reform sample). Needed to match Stata exactly.
- The paper labels the R² as "adjusted R²"; we report the (unadjusted) R², which matches the published values.
- Figure B2: the "world" mean is replaced by the sample mean per year; the reform year is the first full year after the law (`year_cbi`).
- Figures are rebuilt in ggplot2 without the authors' code; content is identical, layout differs.
- Result: all 132 numbers of Tables 1 and 2 match the paper (largest deviation 0.0005, rounding).

## Data source

`data/policyreformbpea.dta` is taken unchanged from the authors' replication package.
Original package: Daron Acemoglu, Data Archive, MIT,
<https://economics.mit.edu/people/faculty/daron-acemoglu/data-archive>
(entry "When Does Policy Reform Work"). The authors' code is not included in this repository.

## Website (Problem Set 4)

`docs/` is a static website (HTML/CSS/JavaScript, no build step) served with GitHub Pages from the `master` branch, folder `/docs`. All numbers come from `docs/data.js`, which `scripts/08_export_web.R` writes from the outputs of scripts 03 and 06. To update the site, rerun `main.R` and commit `docs/data.js`.
