# Replication: Acemoglu, Johnson, Querubín and Robinson (2008)

Partial replication of "When Does Policy Reform Work? The Case of Central Bank Independence",
*Brookings Papers on Economic Activity*, Spring 2008, 351–418.
Course: Empirical Methods, HS 2026, Problem Set 3.

## Setup
Requires R >= 4.6. Run `renv::restore()` after cloning.

## How to run

1. Open `cbi-replication.Rproj` in RStudio.
2. Run `renv::restore()` to install the package versions in `renv.lock`.
3. Run `main.R`. It executes all scripts in `scripts/` in order and writes every table and figure to `output/`.

## Folder structure

```
├── README.md
├── main.R                  runs 01–07, prints sessionInfo()
├── data/
│   ├── policyreformbpea.dta   authors' dataset, unchanged
│   └── paper_values.csv       published values for the comparison
├── R/functions.R           helper functions
├── scripts/                01_import.R … 07_compare.R
└── renv.lock               package versions
```

## Scripts and outputs

| Script | Produces |
|---|---|
| `01_import.R` | TODO |
| `02_checks.R` | TODO |
| `03_main_result.R` | TODO |
| `04_figures.R` | TODO |
| `05_validity.R` | TODO |
| `06_extension.R` | TODO |
| `07_compare.R` | TODO |

## Data source

`data/policyreformbpea.dta` is taken unchanged from the authors' replication package.
Original package: Daron Acemoglu, Data Archive, MIT,
<https://economics.mit.edu/people/faculty/daron-acemoglu/data-archive>
(entry "When Does Policy Reform Work"). The authors' code is not included in this repository.

## Main assumptions

- TODO
