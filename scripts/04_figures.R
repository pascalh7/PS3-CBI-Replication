# =============================================================================
# 04_figures.R  –  Figure 3 und Figure B2 (Acemoglu et al. 2008, BPEA)
# -----------------------------------------------------------------------------
# Input:   panel (aus 01_import.R)
# Output:  output/figures/fig3.pdf,  output/figures/fig3_data.csv
#          output/figures/figB2.pdf, output/figures/figB2_data.csv
# Plan:    D7 (Cutoffs), D9 (Weltmittel = Stichprobenmittel pro Jahr), D13
# Objekte: alle mit Präfix fig_ / fig3_ / figB2_, damit main.R keine Objekte
#          aus früheren Skripten überschreibt
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(ggplot2)
  library(readr)
  library(here)
})

if (!exists("panel")) source(here("scripts", "01_import.R"))

fig_dir <- here("output", "figures")
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)

fig_group_levels <- c("Weak constraints", "Medium constraints", "Strong constraints")
fig_group_cols   <- c("Weak constraints"   = "#D55E00",
                      "Medium constraints" = "#0072B2",
                      "Strong constraints" = "#009E73")


# -----------------------------------------------------------------------------
# Figure 3: Verteilung der Länder nach durchschnittlichen Executive Constraints
# -----------------------------------------------------------------------------

fig3_countries <- panel |>
  distinct(country, xconst_mean, xconst_low, xconst_med, xconst_high) |>
  mutate(group = case_when(
    xconst_low  == 1 ~ "Weak constraints",
    xconst_med  == 1 ~ "Medium constraints",
    xconst_high == 1 ~ "Strong constraints"
  ),
  group = factor(group, levels = fig_group_levels))

stopifnot(nrow(fig3_countries) == 52,                       # xconst_* konstant je Land
          all(table(fig3_countries$group) == c(8, 25, 19))) # Gruppen wie im Paper

# Cutoffs: Mittelwert ± 1 Populations-SD über die 52 Länder (D7)
fig3_mean   <- mean(fig3_countries$xconst_mean)
fig3_sd     <- sqrt(mean((fig3_countries$xconst_mean - fig3_mean)^2))
fig3_cut_lo <- fig3_mean - fig3_sd
fig3_cut_hi <- fig3_mean + fig3_sd
stopifnot(abs(fig3_cut_lo - 3.9146) < 1e-4, abs(fig3_cut_hi - 6.9851) < 1e-4)

# Bins wie im Original; die Grenze 3.90/3.91 ist der untere Cutoff
fig3_bin_labels <- c("1.0-1.99", "2.0-2.99", "3.0-3.90", "3.91-4.99",
                     "5.0-5.99", "6.0-6.99", "7.0")
fig3_countries <- fig3_countries |>
  mutate(bin = cut(xconst_mean,
                   breaks = c(1, 2, 3, fig3_cut_lo, 5, 6, 7, 7.01),
                   labels = fig3_bin_labels, right = FALSE, include.lowest = TRUE))
stopifnot(!anyNA(fig3_countries$bin))
# Erwartete Anzahl je Bin (Kontrolle aus dem Datensatz): 1, 2, 5, 14, 6, 5, 19

fig3 <- ggplot(fig3_countries, aes(x = bin, fill = group)) +
  geom_bar(width = 0.8) +
  # Cutoffs liegen genau zwischen Bin 3|4 und Bin 6|7
  geom_vline(xintercept = c(3.5, 6.5), linetype = "dashed", colour = "grey40") +
  annotate("text", x = c(3.5, 6.5), y = Inf, vjust = 1.5, hjust = -0.05, size = 3,
           label = sprintf("%.3f", c(fig3_cut_lo, fig3_cut_hi)), colour = "grey30") +
  scale_x_discrete(drop = FALSE) +
  scale_y_continuous(breaks = seq(0, 20, 5), expand = expansion(mult = c(0, 0.08))) +
  scale_fill_manual(values = fig_group_cols, name = NULL) +
  labs(x = "Average constraints on the executive, 1972-2004",
       y = "Number of countries") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom", panel.grid.major.x = element_blank())

ggsave(file.path(fig_dir, "fig3.pdf"), fig3, width = 6.5, height = 4)
write_csv(fig3_countries |> select(country, xconst_mean, group, bin),
          file.path(fig_dir, "fig3_data.csv"))


# -----------------------------------------------------------------------------
# Figure B2: Medium-Länder, normalisierte Inflation minus Jahresmittel
# Weltmittel fehlt im Datensatz -> Stichprobenmittel aller Länder pro Jahr (D9)
# -----------------------------------------------------------------------------

figB2_year_mean <- panel |>
  group_by(year) |>
  summarise(sample_mean = mean(inflation, na.rm = TRUE), .groups = "drop")

figB2_data <- panel |>
  filter(xconst_med == 1) |>
  left_join(figB2_year_mean, by = "year") |>
  mutate(infl_rel      = inflation - sample_mean,
         country_label = tools::toTitleCase(tolower(country))) |>
  select(country, country_label, year, inflation, sample_mean, infl_rel, year_cbi)

figB2_cbi_lines <- figB2_data |>
  distinct(country_label, year_cbi) |>
  filter(!is.na(year_cbi))

stopifnot(n_distinct(figB2_data$country) == 25,  # 25 Medium-Länder
          nrow(figB2_cbi_lines) == 23)           # davon 23 mit Reform

figB2 <- ggplot(figB2_data, aes(x = year, y = infl_rel)) +
  geom_hline(yintercept = 0, colour = "grey70", linewidth = 0.3) +
  geom_vline(data = figB2_cbi_lines, aes(xintercept = year_cbi),
             linetype = "dashed", colour = "#D55E00") +
  geom_line(linewidth = 0.4, na.rm = TRUE) +
  facet_wrap(~ country_label, ncol = 5) +
  scale_x_continuous(breaks = c(1975, 1990, 2005)) +
  labs(x = NULL,
       y = "Normalized inflation minus sample mean",
       caption = "Dashed line: year of central bank independence (year_cbi).") +
  theme_minimal(base_size = 9) +
  theme(panel.grid.minor = element_blank(),
        strip.text = element_text(face = "bold"))

ggsave(file.path(fig_dir, "figB2.pdf"), figB2, width = 8, height = 9)
write_csv(figB2_data, file.path(fig_dir, "figB2_data.csv"))

message("04_figures: fig3 und figB2 gespeichert in output/figures/")
