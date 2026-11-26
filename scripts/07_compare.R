# =============================================================================
# 07_compare.R  –  Replikation neben Original, Ampel (D15)
# -----------------------------------------------------------------------------
# Input:   output/tables/table1.csv, table2.csv (aus 03_main_result.R)
#          data/paper_values.csv (Originalwerte aus Table 1 und 2 des Papers)
# Output:  output/tables/comparison.csv      alle Zellen mit Differenz und Ampel
#          output/tables/comparison.tex      Zusammenfassung für den Bericht (V24)
# Plan:    D15 (Ampel), V13, V24
# Ampel:   grün  = gleich nach Rundung auf die Stellen des Papers oder |Diff| ≤ 0.001
#          gelb  = |Diff| ≤ 0.005
#          rot   = sonst
# Objekte: Präfix cmp_, damit main.R nichts überschreibt (D27)
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(here)
})

cmp_tab_dir <- here("output", "tables")
cmp_files   <- file.path(cmp_tab_dir, c("table1.csv", "table2.csv"))
if (!all(file.exists(cmp_files))) source(here("scripts", "03_main_result.R"))

cmp_ours  <- bind_rows(lapply(cmp_files, read.csv, stringsAsFactors = FALSE))
cmp_paper <- read.csv(here("data", "paper_values.csv"), stringsAsFactors = FALSE)

# Jeder Originalwert braucht genau einen replizierten Wert
cmp <- cmp_paper |>
  left_join(cmp_ours, by = c("table", "column", "stat")) |>
  rename(ours = value)
stopifnot(nrow(cmp) == nrow(cmp_paper), !anyNA(cmp$ours))

cmp <- cmp |>
  mutate(
    ours_rounded = round(ours, digits),
    diff         = ours - paper,
    same_rounded = abs(ours_rounded - paper) < 1e-9,
    ampel = case_when(
      same_rounded | abs(diff) <= 0.001 ~ "green",
      abs(diff) <= 0.005                ~ "yellow",
      TRUE                              ~ "red"
    )
  )

write.csv(cmp, file.path(cmp_tab_dir, "comparison.csv"), row.names = FALSE)


# -----------------------------------------------------------------------------
# Zusammenfassung pro Tabelle und Liste der Zellen, die nach Rundung abweichen
# -----------------------------------------------------------------------------

cmp_summary <- cmp |>
  group_by(table) |>
  summarise(cells    = n(),
            green    = sum(ampel == "green"),
            yellow   = sum(ampel == "yellow"),
            red      = sum(ampel == "red"),
            max_diff = max(abs(diff)),
            .groups  = "drop")

cmp_stat_label <- function(stat) {
  grp <- c(cbixconlow = "weak", cbixconmed = "medium", cbixconhigh = "strong",
           cbi_dummy = "CBI")
  g <- sub("^(coef|se|lr_p|lr|p_cbi_lags)_", "", stat)
  g <- ifelse(g %in% names(grp), grp[g], g)
  case_when(
    startsWith(stat, "coef_")       ~ paste0("Coefficient, ", g),
    startsWith(stat, "se_")         ~ paste0("SE, ", g),
    startsWith(stat, "lr_p_")       ~ paste0("p-value long-run, ", g),
    startsWith(stat, "lr_")         ~ paste0("Long-run effect, ", g),
    startsWith(stat, "p_cbi_lags_") ~ paste0("p-value CBI lags, ", g),
    stat == "p_infl_lags"           ~ "p-value inflation lags",
    stat == "p_med_weak"            ~ "p-value medium = weak",
    stat == "p_med_strong"          ~ "p-value medium = strong",
    stat == "n"                     ~ "Observations",
    stat == "r2"                    ~ "R$^2$",
    TRUE                            ~ stat
  )
}

cmp_off <- cmp |>
  filter(!same_rounded) |>
  arrange(table, column) |>
  mutate(label = cmp_stat_label(stat))

cmp_fmt <- function(x, d) mapply(function(v, k) formatC(v, format = "f", digits = k), x, d)

cmp_tex <- c(
  "\\begin{table}[htbp]", "\\centering", "\\small",
  "\\caption{Replication compared with the original (Tables 1 and 2)}",
  "\\label{tab:comparison}",
  "\\begin{tabular}{lcccccc}", "\\toprule",
  "Table & Cells & Green & Yellow & Red & Max.\\ $|$difference$|$ \\\\", "\\midrule",
  sprintf("%s & %d & %d & %d & %d & %s \\\\", cmp_summary$table, cmp_summary$cells,
          cmp_summary$green, cmp_summary$yellow, cmp_summary$red,
          cmp_fmt(cmp_summary$max_diff, 4)),
  "\\bottomrule", "\\end{tabular}"
)

if (nrow(cmp_off) > 0) {
  cmp_tex <- c(
    cmp_tex, "\\par\\medskip",
    "\\begin{tabular}{llccc}", "\\toprule",
    "Table & Cell & Replication & Original & Difference \\\\", "\\midrule",
    sprintf("%s %s & %s & %s & %s & %s \\\\", cmp_off$table, cmp_off$column, cmp_off$label,
            cmp_fmt(cmp_off$ours, 4), cmp_fmt(cmp_off$paper, cmp_off$digits),
            cmp_fmt(cmp_off$diff, 4)),
    "\\bottomrule", "\\end{tabular}"
  )
}

cmp_tex <- c(
  cmp_tex, "\\par\\smallskip",
  paste0("\\parbox{0.95\\linewidth}{\\footnotesize Green: identical after rounding to the ",
         "digits reported in the original, or absolute difference at most 0.001. Yellow: at most ",
         "0.005. Red: larger. The second panel lists all cells that differ after rounding.}"),
  "\\end{table}"
)
writeLines(cmp_tex, file.path(cmp_tab_dir, "comparison.tex"))

if (any(cmp$ampel == "red")) {
  warning("07_compare: ", sum(cmp$ampel == "red"), " rote Zellen, siehe comparison.csv",
          call. = FALSE)
}
message(sprintf("07_compare: %d Zellen, %d grün, %d gelb, %d rot",
                nrow(cmp), sum(cmp$ampel == "green"), sum(cmp$ampel == "yellow"),
                sum(cmp$ampel == "red")))
