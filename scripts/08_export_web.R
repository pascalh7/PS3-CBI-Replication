# =============================================================================
# 08_export_web.R  –  Daten für die Website (Problem Set 4)
# -----------------------------------------------------------------------------
# Input:   panel (01_import.R); output/tables/table2.csv (03);
#          output/extension/ext_eventstudy*.csv (06); data/paper_values.csv
# Output:  docs/data.js  (window.SITE_DATA = {...}), von docs/index.html geladen
# Inhalt:  Table 2 repliziert vs. Paper, Event-Study nach Gruppe,
#          Cutoff-Raster (Mittelwert ± k · SD, k = 0.50 … 1.50) für Spezifikation 2-1,
#          Länder mit durchschnittlichen Executive Constraints und Reformjahr
# Objekte: Präfix web_
# Erst nach der PS3-Abgabe ins Repo (D21)
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(jsonlite)
  library(here)
})

if (!exists("panel")) source(here("scripts", "01_import.R"))
source(here("R", "functions.R"))

web_need <- here("output", c("tables/table2.csv", "extension/ext_eventstudy.csv",
                             "extension/ext_eventstudy_tests.csv"))
if (!all(file.exists(web_need))) {
  stop("08_export_web: zuerst main.R laufen lassen (fehlende Outputs aus 03/06)")
}

# --- Table 2: repliziert neben Paper -----------------------------------------
web_t2 <- read_csv(web_need[1], show_col_types = FALSE) |>
  left_join(read_csv(here("data", "paper_values.csv"), show_col_types = FALSE) |>
              filter(table == "Table 2") |> select(column, stat, paper),
            by = c("column", "stat"))

# --- Event-Study -------------------------------------------------------------
web_es <- read_csv(web_need[2], show_col_types = FALSE) |>
  select(group, estimator, rel, estimate, ci_lo, ci_hi) |>
  filter(rel >= -5, rel <= 8)
web_es_tests <- read_csv(web_need[3], show_col_types = FALSE)

# --- Länder ------------------------------------------------------------------
web_countries <- panel |>
  distinct(country, xconst_mean, year_cbi) |>
  mutate(country = tools::toTitleCase(tolower(country))) |>
  arrange(xconst_mean)
stopifnot(nrow(web_countries) == 52)

# --- Cutoff-Raster: Gruppen = Mittelwert ± k · SD (Populations-SD, D7) ----------
web_mean <- mean(web_countries$xconst_mean)
web_sd   <- sqrt(mean((web_countries$xconst_mean - web_mean)^2))

web_cutoffs <- bind_rows(lapply(seq(0.5, 1.5, by = 0.05), function(k) {
  lo <- web_mean - k * web_sd
  hi <- web_mean + k * web_sd
  d <- panel |>
    mutate(g_low = as.numeric(xconst_mean < lo), g_high = as.numeric(xconst_mean > hi),
           g_med = 1 - g_low - g_high,
           cbi_low = cbi_dummy * g_low, cbi_med = cbi_dummy * g_med,
           cbi_high = cbi_dummy * g_high)
  sizes <- d |> distinct(country, g_low, g_med, g_high) |>
    summarise(weak = sum(g_low), medium = sum(g_med), strong = sum(g_high))
  rhs <- c("cbi_low", "cbi_med", "cbi_high")[c(sizes$weak, sizes$medium, sizes$strong) > 0]
  m  <- fe_ols(d, rhs)
  b  <- coef(m)
  se <- sqrt(diag(vcov(m))[names(b)])
  data.frame(k = round(k, 2), lo = lo, hi = hi,
             n_weak = sizes$weak, n_medium = sizes$medium, n_strong = sizes$strong,
             group = c(cbi_low = "Weak", cbi_med = "Medium", cbi_high = "Strong")[names(b)],
             estimate = unname(b), se = unname(se),
             p = 2 * pt(abs(b / se), n_clusters(m) - 1, lower.tail = FALSE),
             row.names = NULL)
}))
# k = 1 muss Table 2, Spalte (1) reproduzieren
stopifnot(abs(web_cutoffs$estimate[web_cutoffs$k == 1 & web_cutoffs$group == "Medium"]
              - (-0.071)) < 5e-4)

# --- Export ------------------------------------------------------------------
web_data <- list(
  generated = format(Sys.Date()),
  mean_xconst = web_mean, sd_xconst = web_sd,
  table2 = web_t2, eventstudy = web_es, eventstudy_tests = web_es_tests,
  countries = web_countries, cutoffs = web_cutoffs
)
dir.create(here("docs"), showWarnings = FALSE)
writeLines(paste0("window.SITE_DATA = ",
                  toJSON(web_data, dataframe = "rows", digits = 6, na = "null",
                         auto_unbox = TRUE), ";"),
           here("docs", "data.js"), useBytes = TRUE)

message("08_export_web: docs/data.js geschrieben")
