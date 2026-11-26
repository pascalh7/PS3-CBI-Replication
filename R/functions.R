# =============================================================================
# R/functions.R  –  Hilfsfunktionen für 03_main_result.R (und 05–07)
# -----------------------------------------------------------------------------
# fe_ols()          Two-Way-FE-OLS wie Stata «reg … i.country i.year, cluster()»
# lr_effect()       Long-Run-Effekt mit Delta-Methode, t-Test mit G − 1 df (D5)
# lr_diff()         Differenz zweier Long-Run-Effekte (Gleichheitstest)
# wald_G1()         Linearer Wald-Test, F(q, G − 1) wie Stata «test» (D5)
# summarise_model() Alle Kennzahlen eines Modells als lange Tabelle (numerisch)
# table_layout()    Lange Tabelle -> Layout wie im Paper (formatierte Strings)
# write_tex_table() Layout -> LaTeX (booktabs) für Overleaf (D12)
# =============================================================================

# Namen der fünf vorberechneten Lags einer Variable (D3): x_lag, x_lag2 … x_lag5
lag_names <- function(v) paste0(v, "_lag", c("", 2:5))

# Two-Way-FE-OLS mit Cluster-SE nach Land.
# SE wie Stata (D4): CR1 mit K = alle Parameter inkl. Dummies -> K.fixef = "full",
# Faktor G/(G−1) · (n−1)/(n−K). t-Tests mit G − 1 df (t.df = "min").
fe_ols <- function(data, rhs, y = "inflation") {
  fml <- as.formula(paste(y, "~", paste(rhs, collapse = " + "), "| country + year"),
                    env = globalenv())  # verhindert, dass models.rds Datenkopien enthält
  m <- fixest::feols(fml, data = data, cluster = ~country,
                     ssc = fixest::ssc(K.adj = TRUE, K.fixef = "full",
                                       G.adj = TRUE, t.df = "min"))
  # Anzahl Cluster (= Länder in der Schätzstichprobe), für die df der Tests (D5)
  m$n_clusters <- length(unique(data$country[fixest::obs(m)]))
  m
}

n_clusters <- function(m) m$n_clusters

# Gradient und Wert des Long-Run-Effekts  Σ φ_terms / (1 − Σ ζ_lags)
.lr_parts <- function(m, terms, lags = lag_names("inflation")) {
  b   <- coef(m)
  den <- 1 - sum(b[lags])
  num <- sum(b[terms])
  g   <- setNames(numeric(length(b)), names(b))
  g[terms] <- 1 / den
  g[lags]  <- num / den^2
  list(est = num / den, grad = g)
}

# Long-Run-Effekt mit Delta-Methode; p-Wert aus t(G − 1) wie Stata «testnl» (D5)
lr_effect <- function(m, terms, lags = lag_names("inflation")) {
  x  <- .lr_parts(m, terms, lags)
  se <- sqrt(drop(t(x$grad) %*% vcov(m) %*% x$grad))
  p  <- 2 * pt(abs(x$est / se), df = n_clusters(m) - 1, lower.tail = FALSE)
  list(estimate = x$est, se = se, p = p)
}

# Test H0: LR(terms1) = LR(terms2), Delta-Methode, t(G − 1)
lr_diff <- function(m, terms1, terms2, lags = lag_names("inflation")) {
  a  <- .lr_parts(m, terms1, lags)
  b  <- .lr_parts(m, terms2, lags)
  g  <- a$grad - b$grad
  se <- sqrt(drop(t(g) %*% vcov(m) %*% g))
  p  <- 2 * pt(abs((a$est - b$est) / se), df = n_clusters(m) - 1, lower.tail = FALSE)
  list(estimate = a$est - b$est, se = se, p = p)
}

# Linearer Wald-Test H0: R b = 0 mit F(q, G − 1) wie Stata «test» nach reg, cluster() (D5).
# R: Matrix mit Spaltennamen = Koeffizientennamen (Hilfen: joint_zero(), contrast()).
wald_G1 <- function(m, R) {
  k  <- colnames(R)
  b  <- coef(m)[k]
  V  <- vcov(m)[k, k, drop = FALSE]
  Rb <- R %*% b
  W  <- drop(t(Rb) %*% solve(R %*% V %*% t(R)) %*% Rb)
  q  <- nrow(R)
  pf(W / q, q, n_clusters(m) - 1, lower.tail = FALSE)
}
joint_zero <- function(terms) {
  matrix(diag(length(terms)), nrow = length(terms), dimnames = list(NULL, terms))
}
contrast <- function(a, b) matrix(c(1, -1), nrow = 1, dimnames = list(NULL, c(a, b)))

# Alle Kennzahlen eines Modells wie im Paper, als lange numerische Tabelle.
# treat: Treatment-Variablen (Table 1: "cbi_dummy"; Table 2: die drei Interaktionen).
# Lags werden am Modell erkannt: Inflations-Lags -> Long-Run-Effekte, CBI-Lags -> Summe.
summarise_model <- function(m, treat, column, sample_cbi) {
  b  <- coef(m)
  V  <- vcov(m)
  se <- setNames(sqrt(diag(V)), colnames(V))  # diag() verliert bei 1×1-Matrizen die Namen
  infl_lags <- lag_names("inflation")
  has_il <- all(infl_lags %in% names(b))
  has_cl <- all(lag_names(treat[1]) %in% names(b))
  terms  <- lapply(setNames(treat, treat), function(v) if (has_cl) c(v, lag_names(v)) else v)

  out <- list()
  for (v in treat) {
    out[[paste0("coef_", v)]] <- b[[v]]
    out[[paste0("se_", v)]]   <- se[[v]]
  }
  if (has_il) {
    for (v in treat) {
      l <- lr_effect(m, terms[[v]])
      out[[paste0("lr_", v)]]   <- l$estimate
      out[[paste0("lr_p_", v)]] <- l$p
    }
    out$p_infl_lags <- wald_G1(m, joint_zero(infl_lags))
  }
  if (has_cl) {
    for (v in treat) out[[paste0("p_cbi_lags_", v)]] <- wald_G1(m, joint_zero(terms[[v]]))
  }
  # Table 2: Gleichheitstests medium = weak / strong; ohne Lags Short-Run, sonst Long-Run
  if (all(c("cbixconlow", "cbixconmed", "cbixconhigh") %in% treat)) {
    if (has_il) {
      out$p_med_weak   <- lr_diff(m, terms$cbixconmed, terms$cbixconlow)$p
      out$p_med_strong <- lr_diff(m, terms$cbixconmed, terms$cbixconhigh)$p
    } else {
      out$p_med_weak   <- wald_G1(m, contrast("cbixconmed", "cbixconlow"))
      out$p_med_strong <- wald_G1(m, contrast("cbixconmed", "cbixconhigh"))
    }
  }
  out$has_infl_lags <- as.numeric(has_il)
  out$has_cbi_lags  <- as.numeric(has_cl)
  out$sample_cbi    <- as.numeric(sample_cbi)
  out$n             <- nobs(m)
  out$r2            <- unname(fixest::r2(m, "r2"))  # «Adjusted R²» im Paper ist das R² (D10)

  data.frame(column = column, stat = names(out), value = unname(unlist(out)),
             stringsAsFactors = FALSE)
}

# Lange Tabelle -> Layout wie im Paper.
# rows: data.frame mit stat, label, type (coef/se/p/n/r2/yesno/sample), section
table_layout <- function(res, rows) {
  cols <- unique(res$column)
  get  <- function(stat, col) {
    v <- res$value[res$stat == stat & res$column == col]
    if (length(v) == 1) v else NA_real_
  }
  fmt <- function(x, type) {
    if (is.na(x)) return("")
    switch(type,
           coef   = sprintf("%.3f", x),
           se     = sprintf("(%.3f)", x),
           p      = sprintf("[%.3f]", x),
           n      = format(round(x), big.mark = ","),
           r2     = sprintf("%.2f", x),
           yesno  = if (x == 1) "Yes" else "No",
           sample = if (x == 1) "CBI change" else "Full")
  }
  out <- data.frame(label = rows$label, stringsAsFactors = FALSE)
  for (cl in cols) {
    out[[cl]] <- unname(mapply(function(s, t) fmt(get(s, cl), t),
                               rows$stat, rows$type, USE.NAMES = FALSE))
  }
  attr(out, "section") <- rows$section
  out
}

# Layout -> LaTeX-Tabelle (booktabs). \midrule zwischen den Abschnitten.
write_tex_table <- function(tab, file, caption, label, note) {
  esc  <- function(x) gsub("([%&_#])", "\\\\\\1", x)
  sec  <- attr(tab, "section")
  cols <- names(tab)[-1]
  body <- character(0)
  for (i in seq_len(nrow(tab))) {
    if (i > 1 && sec[i] != sec[i - 1]) body <- c(body, "\\midrule")
    cells <- c(tab$label[i], esc(unlist(tab[i, -1])))
    body  <- c(body, paste0(paste(cells, collapse = " & "), " \\\\"))
  }
  lines <- c("\\begin{table}[htbp]", "\\centering", "\\small",
             sprintf("\\caption{%s}", caption), sprintf("\\label{%s}", label),
             sprintf("\\begin{tabular}{l%s}", strrep("c", length(cols))),
             "\\toprule",
             paste0(paste(c("", cols), collapse = " & "), " \\\\"),
             "\\midrule", body, "\\bottomrule", "\\end{tabular}",
             "\\par\\smallskip", sprintf("\\parbox{0.95\\linewidth}{\\footnotesize %s}", note),
             "\\end{table}")
  writeLines(lines, file)
}
