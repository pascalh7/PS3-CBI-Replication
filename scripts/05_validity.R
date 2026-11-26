# =============================================================================
# 05_validity.R  –  Checks zur internen Validität, Frage (d)
# -----------------------------------------------------------------------------
# Input:   panel, panel_cbi (aus 01_import.R); R/functions.R
# Output:  output/validity/*.csv, output/validity/validity_loo.pdf
# Inhalt:  V1 Table 6 (5-Jahres-Lead)          -> Reverse Causality / Mean Reversion
#          V2 OVB-Zerlegung mit Formel          -> Stabilisierungspakete (V14)
#          V3 Nickell-Bias, Grössenordnung      -> Spalten mit Inflations-Lags
#          V4 Ohne Qatar (Fn. 78)               -> Ausreisser
#          V5 Leave-one-country-out             -> Wer trägt den Effekt?
#          V6 Wild-Cluster-Bootstrap (WCR)      -> Inferenz mit wenigen Behandelten
# Hinweis: vor Abgabe auf das kürzen, was im Bericht steht (V20)
# Objekte: Präfix val_
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(ggplot2)
  library(readr)
  library(here)
})

if (!exists("panel")) source(here("scripts", "01_import.R"))
source(here("R", "functions.R"))

val_dir <- here("output", "validity")
dir.create(val_dir, recursive = TRUE, showWarnings = FALSE)

val_grp  <- c("cbixconlow", "cbixconmed", "cbixconhigh")
val_lags <- lag_names("inflation")

# Koeffizient, SE und p-Wert (t mit G − 1 df) ausgewählter Variablen als Tabelle
val_coefs <- function(m, vars, ...) {
  b  <- coef(m)[vars]
  se <- sqrt(diag(vcov(m))[vars])
  data.frame(..., term = vars, estimate = unname(b), se = unname(se),
             p = 2 * pt(abs(b / se), n_clusters(m) - 1, lower.tail = FALSE),
             n = nobs(m), row.names = NULL)
}


# -----------------------------------------------------------------------------
# V1  Table 6: 5-Jahres-Lead der CBI-Interaktionen (maketable6.do)
#     Positive Lead-Koeffizienten = Inflation war schon vor der Reform erhöht
# -----------------------------------------------------------------------------

val_leads <- paste0(val_grp, "_lead5")
val_t6_spec <- list(
  "(1)" = list(data = panel,     rhs = c(val_grp, val_leads)),
  "(2)" = list(data = panel,     rhs = c(val_grp, val_leads, val_lags)),
  "(3)" = list(data = panel_cbi, rhs = c(val_grp, val_leads)),
  "(4)" = list(data = panel_cbi, rhs = c(val_grp, val_leads, val_lags))
)
val_t6 <- bind_rows(lapply(names(val_t6_spec), function(col) {
  s <- val_t6_spec[[col]]
  val_coefs(fe_ols(s$data, s$rhs), c(val_grp, val_leads), column = col)
}))

# Kontrolle gegen das Paper (Table 6): N und Lead × medium in Spalte (1)
stopifnot(all(unique(val_t6[, c("column", "n")])$n == c(1514, 1344, 1180, 1052)),
          abs(val_t6$estimate[val_t6$column == "(1)" & val_t6$term == "cbixconmed_lead5"]
              - 0.083) < 5e-4)
write_csv(val_t6, file.path(val_dir, "validity_t6_leads.csv"))


# -----------------------------------------------------------------------------
# V2  OVB-Zerlegung (Spezifikation 2-1):  φ_kurz − φ_lang = β_z · δ
#     δ aus der Hilfsregression z ~ CBI-Interaktionen | FE, gleiche Stichprobe.
#     z = Wechselkursflexibilität (exflex_g) bzw. log BIP (log_gdp), wie T7
# -----------------------------------------------------------------------------

val_ovb <- bind_rows(lapply(c("exflex_g", "log_gdp"), function(z) {
  d       <- panel |> filter(!is.na(.data[[z]]), !is.na(inflation))
  m_short <- fe_ols(d, val_grp)
  m_long  <- fe_ols(d, c(val_grp, z))
  m_aux   <- fe_ols(d, val_grp, y = z)
  beta_z  <- coef(m_long)[[z]]
  delta   <- coef(m_aux)[val_grp]
  data.frame(z = z, term = val_grp,
             phi_short = unname(coef(m_short)[val_grp]),
             phi_long  = unname(coef(m_long)[val_grp]),
             beta_z    = beta_z,
             delta     = unname(delta),
             bias      = unname(beta_z * delta),
             n         = nobs(m_short), row.names = NULL)
}))
# Die Zerlegung ist bei gleicher Stichprobe eine exakte OLS-Identität
stopifnot(all(abs(val_ovb$phi_short - val_ovb$phi_long - val_ovb$bias) < 1e-8))
write_csv(val_ovb, file.path(val_dir, "validity_ovb.csv"))


# -----------------------------------------------------------------------------
# V3  Nickell-Bias: Näherung −(1 + ρ)/(T − 1) für ρ = Σ ζ (Spezifikation 2-2)
# -----------------------------------------------------------------------------

val_m22  <- fe_ols(panel, c(val_grp, val_lags))
val_rho  <- sum(coef(val_m22)[val_lags])
val_T    <- nobs(val_m22) / n_clusters(val_m22)
val_nick <- data.frame(rho_hat = val_rho, T_avg = val_T,
                       nickell_bias = -(1 + val_rho) / (val_T - 1))
write_csv(val_nick, file.path(val_dir, "validity_nickell.csv"))


# -----------------------------------------------------------------------------
# V4  Ohne Qatar (Fussnote 78 behauptet Robustheit ohne Beleg)
# -----------------------------------------------------------------------------

val_noqat <- filter(panel, country != "QATAR")
stopifnot(nrow(val_noqat) == nrow(panel) - 34)
val_qatar <- bind_rows(
  val_coefs(fe_ols(panel,     val_grp), val_grp, spec = "2-1", sample = "all"),
  val_coefs(fe_ols(val_noqat, val_grp), val_grp, spec = "2-1", sample = "without Qatar")
)
write_csv(val_qatar, file.path(val_dir, "validity_qatar.csv"))


# -----------------------------------------------------------------------------
# V5  Leave-one-country-out (Spezifikation 2-1)
# -----------------------------------------------------------------------------

val_countries <- sort(unique(panel$country))
val_loo <- bind_rows(lapply(val_countries, function(cn) {
  val_coefs(fe_ols(filter(panel, country != cn), val_grp), val_grp, dropped = cn)
})) |>
  left_join(distinct(panel, country, xconst_low, xconst_med, xconst_high, year_cbi),
            by = c("dropped" = "country"))
write_csv(val_loo, file.path(val_dir, "validity_loo.csv"))

val_loo_base <- val_coefs(fe_ols(panel, val_grp), val_grp)
val_loo_plot <- val_loo |>
  filter(term %in% c("cbixconlow", "cbixconmed")) |>
  mutate(term = recode(term, cbixconlow = "CBI x weak", cbixconmed = "CBI x medium"),
         dropped = tools::toTitleCase(tolower(dropped)))
val_loo_fig <- ggplot(val_loo_plot, aes(x = estimate, y = reorder(dropped, estimate))) +
  geom_vline(data = val_loo_base |>
               filter(term %in% c("cbixconlow", "cbixconmed")) |>
               mutate(term = recode(term, cbixconlow = "CBI x weak",
                                    cbixconmed = "CBI x medium")),
             aes(xintercept = estimate), linetype = "dashed", colour = "grey40") +
  geom_vline(xintercept = 0, colour = "grey70") +
  geom_point(size = 1.2) +
  facet_wrap(~ term, scales = "free_x") +
  labs(x = "Coefficient when the country is dropped (specification 2-1)",
       y = NULL, caption = "Dashed line: full-sample estimate.") +
  theme_minimal(base_size = 8)
ggsave(file.path(val_dir, "validity_loo.pdf"), val_loo_fig, width = 7, height = 8)


# -----------------------------------------------------------------------------
# V6  Wild-Cluster-Restricted-Bootstrap (Rademacher, B = 9'999) für 2-1 und 2-4
#     FE werden einmal herausprojiziert (FWL); t* mit Cluster-Sandwich.
#     Kleinstichproben-Faktoren kürzen sich im t-Verhältnis heraus.
# -----------------------------------------------------------------------------

val_wcr <- function(data, rhs, B = 9999, seed = 20261126) {
  d  <- data |> filter(if_all(all_of(c("inflation", rhs)), ~ !is.na(.x)))
  D  <- model.matrix(~ factor(country) + factor(year), data = d)
  qd <- qr(D)
  X  <- qr.resid(qd, as.matrix(d[, rhs]))
  y  <- qr.resid(qd, d$inflation)
  g  <- as.integer(factor(d$country))
  G  <- max(g)
  XtXi <- solve(crossprod(X))
  tstat <- function(yy) {
    b <- XtXi %*% crossprod(X, yy)
    S <- rowsum(X * drop(yy - X %*% b), g)
    V <- XtXi %*% crossprod(S) %*% XtXi
    drop(b) / sqrt(diag(V))
  }
  t_obs <- tstat(y)
  set.seed(seed)
  W <- matrix(sample(c(-1, 1), G * B, replace = TRUE), nrow = G)
  bind_rows(lapply(seq_along(rhs), function(k) {
    Xr  <- X[, -k, drop = FALSE]
    br  <- solve(crossprod(Xr), crossprod(Xr, y))
    fit <- drop(Xr %*% br)
    u   <- y - fit
    t_star <- vapply(seq_len(B), function(b) tstat(qr.resid(qd, fit + u * W[g, b]))[k], numeric(1))
    data.frame(term = rhs[k], t = t_obs[k],
               p_wcr = mean(abs(t_star) >= abs(t_obs[k])),
               G = G, B = B, row.names = NULL)
  }))
}

val_boot <- bind_rows(
  val_wcr(panel,     val_grp) |> mutate(spec = "2-1", .before = 1),
  val_wcr(panel_cbi, val_grp) |> mutate(spec = "2-4", .before = 1)
)
# Zum Vergleich die analytischen p-Werte (t mit G − 1 df)
val_boot <- val_boot |>
  left_join(bind_rows(val_coefs(fe_ols(panel, val_grp),     val_grp, spec = "2-1"),
                      val_coefs(fe_ols(panel_cbi, val_grp), val_grp, spec = "2-4")) |>
              select(spec, term, estimate, p_analytic = p),
            by = c("spec", "term"))
write_csv(val_boot, file.path(val_dir, "validity_bootstrap.csv"))

message("05_validity: Ergebnisse gespeichert in output/validity/")
