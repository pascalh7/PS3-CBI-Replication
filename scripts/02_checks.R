# 02_checks.R
# Input:  panel, panel_cbi (aus 01_import.R)
# Output: output/checks_log.txt, output/tables/desc_stats.csv
# Prüft die vorberechneten Variablen gegen das Paper (Masterplan, "Wie wir validieren")

library(dplyr)
library(here)

if (!exists("panel")) source(here("scripts", "01_import.R"))
dir.create(here("output", "tables"), recursive = TRUE, showWarnings = FALSE)

checks_log <- character()
check <- function(name, ok) {
  checks_log <<- c(checks_log, sprintf("%-50s %s", name, if (isTRUE(ok)) "OK" else "FEHLER"))
  if (!isTRUE(ok)) stop("Check fehlgeschlagen: ", name, call. = FALSE)
}

# 1. Gruppen und Cutoffs (D7) ------------------------------------------------
const <- panel |>
  group_by(country) |>
  summarise(across(c(xconst_mean, xconst_low, xconst_med, xconst_high,
                     cbichange, year_cbi), n_distinct))
check("xconst, Gruppen, cbichange, year_cbi konstant", all(select(const, -country) == 1))

countries <- panel |>
  group_by(country) |>
  slice(1) |>
  ungroup() |>
  mutate(group = case_when(xconst_low  == 1 ~ "weak",
                           xconst_med  == 1 ~ "medium",
                           xconst_high == 1 ~ "strong"))
check("Jedes Land genau einer Gruppe zugeteilt", all(!is.na(countries$group)))

m      <- mean(countries$xconst_mean)
sd_pop <- sqrt(mean((countries$xconst_mean - m)^2))
cuts   <- c(m - sd_pop, m + sd_pop)
check("Cutoffs ca. 3.915 / 6.985 (Populations-SD)", all(abs(cuts - c(3.9146, 6.9851)) < 1e-3))

group_cut <- cut(countries$xconst_mean, c(-Inf, cuts, Inf), right = FALSE,
                 labels = c("weak", "medium", "strong"))
check("Gruppen = Zuteilung ueber Cutoffs", all(as.character(group_cut) == countries$group))

lv <- c("weak", "medium", "strong")
check("Gruppen 8 / 25 / 19",
      all(table(factor(countries$group, lv)) == c(8, 25, 19)))
check("Reformlaender pro Gruppe 6 / 23 / 11",
      all(table(factor(countries$group[countries$cbichange == 1], lv)) == c(6, 23, 11)))

# 2. CBI-Dummy und Interaktionen --------------------------------------------
cbi_expected <- ifelse(is.na(panel$year_cbi), 0, as.numeric(panel$year >= panel$year_cbi))
check("cbi_dummy = 1 genau ab year_cbi", all(panel$cbi_dummy == cbi_expected))

ever_cbi <- panel |>
  group_by(country) |>
  summarise(ever = any(cbi_dummy == 1), cbichange = first(cbichange))
check("cbichange = Land mit cbi_dummy = 1", all(ever_cbi$ever == (ever_cbi$cbichange == 1)))

check("cbixconlow/med/high = cbi_dummy x Gruppe",
      with(panel, all(cbixconlow  == cbi_dummy * xconst_low,
                      cbixconmed  == cbi_dummy * xconst_med,
                      cbixconhigh == cbi_dummy * xconst_high)))

# 3. Inflation (D6) ----------------------------------------------------------
pi_raw <- panel$inflation_unnorm
check("N Inflation 1670 (voll) / 1300 (Reformlaender)",
      sum(!is.na(panel$inflation)) == 1670 && sum(!is.na(panel_cbi$inflation)) == 1300)
check("Rohinflation: Mittel 0.581, Median 0.078",
      round(mean(pi_raw, na.rm = TRUE), 3) == 0.581 &&
        round(median(pi_raw, na.rm = TRUE), 3) == 0.078)
check("inflation = pi / (1 + |pi|)",
      max(abs(panel$inflation - pi_raw / (1 + abs(pi_raw))), na.rm = TRUE) < 1e-4)
check("26 Deflationsjahre", sum(pi_raw < 0, na.rm = TRUE) == 26)

# 4. Deskriptiva pro Gruppe ----------------------------------------------------
desc_stats <- panel |>
  left_join(select(countries, country, group), by = "country") |>
  group_by(group) |>
  summarise(countries   = n_distinct(country),
            treated     = n_distinct(country[cbichange == 1]),
            obs         = sum(!is.na(inflation)),
            mean_infl   = mean(inflation_unnorm, na.rm = TRUE),
            median_infl = median(inflation_unnorm, na.rm = TRUE)) |>
  arrange(match(group, lv))
write.csv(desc_stats, here("output", "tables", "desc_stats.csv"), row.names = FALSE)

checks_log <- c(checks_log,
                sprintf("Cutoffs: %.4f / %.4f", cuts[1], cuts[2]),
                sprintf("Rohinflation: Mittel %.4f, Median %.4f",
                        mean(pi_raw, na.rm = TRUE), median(pi_raw, na.rm = TRUE)))
writeLines(checks_log, here("output", "checks_log.txt"))
message("02_checks: alle ", sum(grepl("OK$", checks_log)), " Checks OK")
checks_log <- c(checks_log,
                sprintf("Cutoffs: %.4f / %.4f", cuts[1], cuts[2]),
                sprintf("Rohinflation: Mittel %.4f, Median %.4f",
                        mean(pi_raw, na.rm = TRUE), median(pi_raw, na.rm = TRUE)),
                sprintf("Abweichung von Gl. 11 > 1e-4: %d Jahre",
                        sum(abs(panel$inflation - pi_raw / (1 + pi_raw)) > 1e-4, na.rm = TRUE)))