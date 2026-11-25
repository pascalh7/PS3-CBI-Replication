# 01_import.R
# Input:  data/policyreformbpea.dta
# Output: panel (alle 52 Länder), panel_cbi (40 Reformländer)

library(haven)
library(dplyr)
library(here)

panel <- read_dta(here("data", "policyreformbpea.dta")) |>
  mutate(across(where(is.labelled), zap_labels))

# Panelstruktur: 52 Länder x 34 Jahre (1972-2005), keine Duplikate
stopifnot(
  n_distinct(panel$country) == 52,
  n_distinct(panel$year) == 34,
  min(panel$year) == 1972, max(panel$year) == 2005,
  nrow(panel) == 1768,
  !anyDuplicated(panel[, c("country", "year")])
)

# Teilstichprobe der Reformländer (Table 1 und 2, Spalten 4-6)
panel_cbi <- filter(panel, cbichange == 1)
stopifnot(n_distinct(panel_cbi$country) == 40)

message("01_import: ", nrow(panel), " Zeilen, ", nrow(panel_cbi), " in panel_cbi")