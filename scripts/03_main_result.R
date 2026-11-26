# =============================================================================
# 03_main_result.R  –  Table 1 und Table 2 (Acemoglu et al. 2008, BPEA)
# -----------------------------------------------------------------------------
# Input:   panel, panel_cbi (aus 01_import.R); R/functions.R
# Output:  output/tables/table1.csv/.tex, output/tables/table2.csv/.tex,
#          output/models.rds
# Plan:    D3 (vorberechnete Lags), D4 (SE wie Stata), D5 (Tests mit G − 1 df),
#          D10 (R² statt «Adjusted R²»), D11 (ganze Table 2, Table 1 als Baseline)
# Vorlage: maketable1.do, maketable2.do (nur lokal, V19)
# Objekte: Präfix t1_ / t2_ / tab_, damit main.R nichts überschreibt
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(fixest)
  library(here)
})

if (!exists("panel")) source(here("scripts", "01_import.R"))
source(here("R", "functions.R"))

tab_dir <- here("output", "tables")
dir.create(tab_dir, recursive = TRUE, showWarnings = FALSE)

stopifnot(nrow(panel) == 1768, nrow(panel_cbi) == 1360,
          all(panel_cbi$cbichange == 1))

tab_infl_lags <- lag_names("inflation")
tab_samples   <- list(full = panel, cbi = panel_cbi)

# Spaltenaufbau wie im Do-File: (1)–(3) volle Stichprobe, (4)–(6) nur Reformländer;
# je ohne Lags / 5 Inflations-Lags / 5 Inflations- und 5 CBI-Lags
tab_spec <- data.frame(
  column = paste0("(", 1:6, ")"),
  sample = rep(c("full", "cbi"), each = 3),
  lags   = rep(c("none", "infl", "infl_cbi"), times = 2),
  stringsAsFactors = FALSE
)

tab_rhs <- function(treat, lags) {
  switch(lags,
         none     = treat,
         infl     = c(treat, tab_infl_lags),
         infl_cbi = c(treat, unlist(lapply(treat, lag_names)), tab_infl_lags))
}

tab_estimate <- function(treat) {
  models <- lapply(seq_len(nrow(tab_spec)), function(i) {
    fe_ols(tab_samples[[tab_spec$sample[i]]], tab_rhs(treat, tab_spec$lags[i]))
  })
  setNames(models, tab_spec$column)
}

tab_results <- function(models, treat) {
  bind_rows(lapply(seq_along(models), function(i) {
    summarise_model(models[[i]], treat, column = tab_spec$column[i],
                    sample_cbi = tab_spec$sample[i] == "cbi")
  }))
}

# Stichprobengrössen wie im Paper (Table 1 und 2 identisch)
tab_n_paper <- c(1670, 1500, 1500, 1300, 1172, 1172)


# -----------------------------------------------------------------------------
# Table 1: Durchschnittseffekt von CBI (Gleichung 12)
# -----------------------------------------------------------------------------

t1_treat   <- "cbi_dummy"
t1_models  <- tab_estimate(t1_treat)
t1_results <- tab_results(t1_models, t1_treat) |> mutate(table = "Table 1", .before = 1)

stopifnot(all(sapply(t1_models, nobs) == tab_n_paper),
          abs(coef(t1_models[["(1)"]])[["cbi_dummy"]] - (-0.036)) < 5e-4,  # Paper 1-1
          abs(coef(t1_models[["(4)"]])[["cbi_dummy"]] - (-0.063)) < 5e-4)  # Paper 1-4

t1_rows <- data.frame(
  stat    = c("coef_cbi_dummy", "se_cbi_dummy", "lr_cbi_dummy", "lr_p_cbi_dummy",
              "p_infl_lags", "p_cbi_lags_cbi_dummy",
              "has_infl_lags", "has_cbi_lags", "sample_cbi", "n", "r2"),
  label   = c("CBI dummy", "", "CBI, long-run effect", "",
              "p-value, five lags of inflation = 0",
              "p-value, current and five lags of CBI = 0",
              "Five lags of inflation", "Five lags of CBI", "Sample",
              "Observations", "R$^2$"),
  type    = c("coef", "se", "coef", "p", "p", "p", "yesno", "yesno", "sample", "n", "r2"),
  section = c(1, 1, 2, 2, 3, 3, 4, 4, 4, 4, 4),
  stringsAsFactors = FALSE
)
t1_table <- table_layout(t1_results, t1_rows)


# -----------------------------------------------------------------------------
# Table 2: CBI × Executive Constraints (Gleichung 13, Hauptergebnis)
# -----------------------------------------------------------------------------

t2_treat   <- c("cbixconlow", "cbixconmed", "cbixconhigh")
t2_models  <- tab_estimate(t2_treat)
t2_results <- tab_results(t2_models, t2_treat) |> mutate(table = "Table 2", .before = 1)

# Guards gegen das Paper (Spalte 2-1 und 2-3); vollständiger Vergleich in 07_compare.R
t2_get <- function(col, stat) t2_results$value[t2_results$column == col & t2_results$stat == stat]
stopifnot(all(sapply(t2_models, nobs) == tab_n_paper),
          abs(t2_get("(1)", "coef_cbixconmed") - (-0.071)) < 5e-4,
          abs(t2_get("(1)", "se_cbixconmed")   -   0.044)  < 5e-4,  # prüft SE-Korrektur (D4)
          abs(t2_get("(3)", "lr_cbixconmed")   - (-0.125)) < 5e-4,
          abs(t2_get("(3)", "lr_p_cbixconmed") -   0.056)  < 5e-4)  # prüft df der Tests (D5)

t2_grp_label <- c(cbixconlow = "weak", cbixconmed = "medium", cbixconhigh = "strong")
t2_rows <- data.frame(
  stat    = c(as.vector(rbind(paste0("coef_", t2_treat), paste0("se_", t2_treat))),
              as.vector(rbind(paste0("lr_", t2_treat), paste0("lr_p_", t2_treat))),
              "p_infl_lags", paste0("p_cbi_lags_", t2_treat),
              "p_med_weak", "p_med_strong",
              "has_infl_lags", "has_cbi_lags", "sample_cbi", "n", "r2"),
  label   = c(as.vector(rbind(paste0("CBI $\\times$ ", t2_grp_label, " constraints"), "")),
              as.vector(rbind(paste0("CBI $\\times$ ", t2_grp_label, ", long-run effect"), "")),
              "p-value, five lags of inflation = 0",
              paste0("p-value, current and five lags of CBI = 0, ", t2_grp_label),
              "p-value, medium = weak", "p-value, medium = strong",
              "Five lags of inflation", "Five lags of CBI interactions", "Sample",
              "Observations", "R$^2$"),
  type    = c(rep(c("coef", "se"), 3), rep(c("coef", "p"), 3),
              rep("p", 6), "yesno", "yesno", "sample", "n", "r2"),
  section = c(rep(1, 6), rep(2, 6), rep(3, 6), rep(4, 5)),
  stringsAsFactors = FALSE
)
t2_table <- table_layout(t2_results, t2_rows)


# -----------------------------------------------------------------------------
# Export
# -----------------------------------------------------------------------------

tab_note <- paste(
  "Dependent variable: normalized inflation. OLS with country and year fixed effects.",
  "Standard errors clustered by country in parentheses (Stata CR1), p-values in brackets",
  "(t and F tests with G $-$ 1 degrees of freedom). Long-run effects: sum of CBI coefficients",
  "divided by one minus the sum of the inflation lags (delta method).",
  "R$^2$ is the unadjusted R$^2$ (reported as adjusted R$^2$ in the original)."
)

write.csv(t1_results, file.path(tab_dir, "table1.csv"), row.names = FALSE)
write.csv(t2_results, file.path(tab_dir, "table2.csv"), row.names = FALSE)

write_tex_table(t1_table, file.path(tab_dir, "table1.tex"),
                caption = "Inflation and central bank independence (replication of Table 1)",
                label = "tab:table1", note = tab_note)
write_tex_table(t2_table, file.path(tab_dir, "table2.tex"),
                caption = paste("Inflation and CBI interacted with constraints on the",
                                "executive (replication of Table 2)"),
                label = "tab:table2",
                note = paste(tab_note, "Equality tests refer to short-run effects in (1) and",
                             "(4) and to long-run effects otherwise."))

saveRDS(list(table1 = t1_models, table2 = t2_models), here("output", "models.rds"))

message("03_main_result: Table 1 und Table 2 gespeichert in output/tables/")
