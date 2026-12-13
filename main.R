# main.R: reproduces all tables and figures of the report
# Before the first run: renv::restore()

library(here)

dir.create(here("output", "tables"),  recursive = TRUE, showWarnings = FALSE)
dir.create(here("output", "figures"), recursive = TRUE, showWarnings = FALSE)
dir.create(here("output", "data"),    recursive = TRUE, showWarnings = FALSE)

source(here("R", "functions.R"))

scripts <- c(
  "01_import.R",
  "02_checks.R",
  "03_main_result.R",
  "04_figures.R",
  "05_validity.R",
  "06_extension.R",
  "07_compare.R",
  "08_export_web.R"   # PS4: writes docs/data.js for the website
)

for (s in scripts) {
  message("Running ", s)
  source(here("scripts", s))
}

sessionInfo()
