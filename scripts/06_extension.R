# =============================================================================
# 06_extension.R  –  Extension, Frage (e) (D14)
# -----------------------------------------------------------------------------
# Input:   panel (aus 01_import.R); R/functions.R
# Output:  output/extension/ext_eventstudy.csv, ext_eventstudy.pdf,
#          ext_eventstudy_tests.csv, ext_cutoffs.csv
# Inhalt:  E1 Event-Study je Gruppe (weak / medium / strong)
#             a) Sun-Abraham (2021), Interaction-Weighted: Kohorte × Ereigniszeit,
#                Kontrollgruppe = 12 Never-treated; gewichtet mit Zellgrössen
#             b) klassische TWFE-Event-Study zum Vergleich (Goodman-Bacon-Problem)
#             Fenster −5 … +8 um year_cbi, Referenz −1, Ränder gebinnt (D14)
#          E2 Cutoffs der Gruppen: ± 0.75 / 1.00 / 1.25 SD, Spezifikation 2-1
# Objekte: Präfix ext_
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(ggplot2)
  library(readr)
  library(here)
})

if (!exists("panel")) source(here("scripts", "01_import.R"))
source(here("R", "functions.R"))

ext_dir <- here("output", "extension")
dir.create(ext_dir, recursive = TRUE, showWarnings = FALSE)


# -----------------------------------------------------------------------------
# E1  Event-Study
# -----------------------------------------------------------------------------

ext_min <- -5          # Fenster; alles davor -> Bin "≤ −6"
ext_max <-  8          # alles danach -> Bin "≥ +9"
ext_ref <- -1          # Referenzperiode

ext_panel <- panel |>
  mutate(group   = case_when(xconst_low == 1 ~ "Weak", xconst_med == 1 ~ "Medium",
                             xconst_high == 1 ~ "Strong"),
         treated = !is.na(year_cbi),
         rel     = year - year_cbi,
         relbin  = pmin(pmax(rel, ext_min - 1), ext_max + 1))   # NA bei Never-treated

# Spaltennamen ohne Minuszeichen: m5 = −5, p3 = +3
ext_lab <- function(l) ifelse(l < 0, paste0("m", abs(l)), paste0("p", l))
ext_levels <- setdiff((ext_min - 1):(ext_max + 1), ext_ref)

ext_eventstudy <- function(grp) {
  # Stichprobe: behandelte Länder der Gruppe + alle Never-treated (Kontrollgruppe)
  d <- ext_panel |>
    filter((treated & group == grp) | !treated, !is.na(inflation))
  cohorts <- sort(unique(d$year_cbi[d$treated]))

  # a) Sun-Abraham: Dummy je Kohorte × Ereigniszeit (ohne Referenz)
  iw_cells <- expand.grid(cohort = cohorts, l = ext_levels)
  iw_cells$var <- paste0("iw_c", iw_cells$cohort, "_", ext_lab(iw_cells$l))
  for (i in seq_len(nrow(iw_cells))) {
    d[[iw_cells$var[i]]] <- as.numeric(d$treated & d$year_cbi == iw_cells$cohort[i] &
                                         d$relbin == iw_cells$l[i])
  }
  iw_cells$n <- vapply(iw_cells$var, function(v) sum(d[[v]]), numeric(1))
  iw_cells   <- iw_cells[iw_cells$n > 0, ]
  m_iw <- fe_ols(d, iw_cells$var)
  iw_cells <- iw_cells[iw_cells$var %in% names(coef(m_iw)), ]   # falls fixest kollineare Dummies entfernt

  # Aggregation je Ereigniszeit: Gewichte = Anteil der Kohorte an den Beobachtungen der Zelle
  b <- coef(m_iw); V <- vcov(m_iw); G1 <- n_clusters(m_iw) - 1
  agg_vec <- function(l) {
    cells <- iw_cells[iw_cells$l == l, ]
    w <- setNames(numeric(length(b)), names(b))
    w[cells$var] <- cells$n / sum(cells$n)
    w
  }
  iw <- bind_rows(lapply(sort(unique(iw_cells$l)), function(l) {
    w  <- agg_vec(l)
    est <- sum(w * b); se <- sqrt(drop(t(w) %*% V %*% w))
    data.frame(rel = l, estimate = est, se = se,
               n_cohorts = sum(iw_cells$l == l), n_obs = sum(iw_cells$n[iw_cells$l == l]))
  })) |> mutate(estimator = "Sun-Abraham")

  # Pre-Trend-Test (−5 … −2 gemeinsam = 0) und mittlerer Effekt 0 … +8
  pre  <- intersect(ext_min:(ext_ref - 1), iw_cells$l)
  post <- intersect(0:ext_max, iw_cells$l)
  R_pre <- do.call(rbind, lapply(pre, agg_vec))
  w_post <- Reduce(`+`, lapply(post, function(l) {
    agg_vec(l) * sum(iw_cells$n[iw_cells$l == l])
  })) / sum(iw_cells$n[iw_cells$l %in% post])
  post_se <- sqrt(drop(t(w_post) %*% V %*% w_post))
  tests <- data.frame(
    group = grp,
    p_pretrend = wald_G1(m_iw, R_pre),
    att_post = sum(w_post * b), att_post_se = post_se,
    att_post_p = 2 * pt(abs(sum(w_post * b) / post_se), G1, lower.tail = FALSE),
    n_treated = length(unique(d$country[d$treated])),
    n_never = length(unique(d$country[!d$treated])),
    n_obs = nobs(m_iw)
  )

  # b) Klassische TWFE-Event-Study: ein Dummy je Ereigniszeit, alle Kohorten gepoolt
  tw_vars <- paste0("tw_", ext_lab(ext_levels))
  for (i in seq_along(ext_levels)) {
    d[[tw_vars[i]]] <- as.numeric(d$treated & d$relbin == ext_levels[i])
  }
  m_tw <- fe_ols(d, tw_vars)
  tw <- data.frame(rel = ext_levels,
                   estimate = unname(coef(m_tw)[tw_vars]),
                   se = unname(sqrt(diag(vcov(m_tw))[tw_vars]))) |>
    mutate(estimator = "TWFE", n_cohorts = NA, n_obs = NA)

  list(coefs = bind_rows(iw, tw) |>
         mutate(group = grp,
                ci_lo = estimate - qt(0.975, G1) * se,
                ci_hi = estimate + qt(0.975, G1) * se),
       tests = tests)
}

ext_groups <- c("Weak", "Medium", "Strong")
ext_res    <- lapply(ext_groups, ext_eventstudy)
ext_es     <- bind_rows(lapply(ext_res, `[[`, "coefs")) |>
  bind_rows(data.frame(rel = ext_ref, estimate = 0, se = 0, ci_lo = 0, ci_hi = 0,
                       estimator = rep(c("Sun-Abraham", "TWFE"), each = 3),
                       group = rep(ext_groups, 2))) |>
  mutate(group = factor(group, levels = ext_groups)) |>
  arrange(group, estimator, rel)
ext_tests  <- bind_rows(lapply(ext_res, `[[`, "tests"))

stopifnot(sum(ext_tests$n_treated) == 40, all(ext_tests$n_never == 12))
write_csv(ext_es,    file.path(ext_dir, "ext_eventstudy.csv"))
write_csv(ext_tests, file.path(ext_dir, "ext_eventstudy_tests.csv"))

ext_fig <- ext_es |>
  filter(rel >= ext_min, rel <= ext_max) |>
  ggplot(aes(x = rel, y = estimate, colour = estimator, shape = estimator)) +
  geom_hline(yintercept = 0, colour = "grey60") +
  geom_vline(xintercept = -0.5, linetype = "dashed", colour = "grey40") +
  geom_pointrange(aes(ymin = ci_lo, ymax = ci_hi),
                  position = position_dodge(width = 0.5), size = 0.25) +
  facet_wrap(~ group, ncol = 1, scales = "free_y") +
  scale_x_continuous(breaks = ext_min:ext_max) +
  scale_colour_manual(values = c("Sun-Abraham" = "#0072B2", "TWFE" = "grey50")) +
  labs(x = "Years relative to central bank independence (reference: -1)",
       y = "Effect on normalized inflation", colour = NULL, shape = NULL,
       caption = paste("Controls: 12 never-treated countries. 95% CI, SE clustered by",
                       "country. End points binned (<= -6, >= +9), not shown.")) +
  theme_minimal(base_size = 10) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank())
ggsave(file.path(ext_dir, "ext_eventstudy.pdf"), ext_fig, width = 7, height = 8)


# -----------------------------------------------------------------------------
# E2  Cutoffs: Gruppen mit Mittelwert ± k · SD (Populations-SD, D7), Spezifikation 2-1
# -----------------------------------------------------------------------------

ext_xc   <- distinct(panel, country, xconst_mean)
ext_mean <- mean(ext_xc$xconst_mean)
ext_sd   <- sqrt(mean((ext_xc$xconst_mean - ext_mean)^2))

ext_cutoffs <- bind_rows(lapply(c(0.75, 1, 1.25), function(k) {
  lo <- ext_mean - k * ext_sd
  hi <- ext_mean + k * ext_sd
  d <- panel |>
    mutate(g_low  = as.numeric(xconst_mean < lo),
           g_high = as.numeric(xconst_mean > hi),
           g_med  = 1 - g_low - g_high,
           cbi_low = cbi_dummy * g_low, cbi_med = cbi_dummy * g_med,
           cbi_high = cbi_dummy * g_high)
  sizes <- d |> distinct(country, g_low, g_med, g_high) |>
    summarise(weak = sum(g_low), medium = sum(g_med), strong = sum(g_high))
  # Gruppen ohne Land (z. B. strong bei 1.25 SD, Cutoff > 7) fallen weg
  rhs <- c("cbi_low", "cbi_med", "cbi_high")[c(sizes$weak, sizes$medium, sizes$strong) > 0]
  m <- fe_ols(d, rhs)
  b <- coef(m); se <- sqrt(diag(vcov(m))[names(b)])
  data.frame(k_sd = k, cut_lo = lo, cut_hi = hi,
             n_weak = sizes$weak, n_medium = sizes$medium, n_strong = sizes$strong,
             term = c(cbi_low = "weak", cbi_med = "medium", cbi_high = "strong")[names(b)],
             estimate = unname(b), se = unname(se),
             p = 2 * pt(abs(b / se), n_clusters(m) - 1, lower.tail = FALSE),
             row.names = NULL)
}))
# k = 1 muss Table 2, Spalte (1) reproduzieren
stopifnot(abs(ext_cutoffs$estimate[ext_cutoffs$k_sd == 1 & ext_cutoffs$term == "medium"]
              - (-0.071)) < 5e-4)
write_csv(ext_cutoffs, file.path(ext_dir, "ext_cutoffs.csv"))

message("06_extension: Ergebnisse gespeichert in output/extension/")
