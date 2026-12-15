# Gemeinsame Datenaufbereitung, Analysen und Grafiken fuer das GFREEPARK-Projekt.
# Voraussetzung: Das Arbeitsverzeichnis ist der Ordner mit den CSV-Dateien.

dateien <- c("Laengsschnittdaten.csv", "Zusatzdaten.csv")
fehlende_dateien <- dateien[!file.exists(dateien)]
if (length(fehlende_dateien) > 0) {
  stop(
    "Folgende Datendateien fehlen im Arbeitsverzeichnis: ",
    paste(fehlende_dateien, collapse = ", "),
    ". Bitte das R-Projekt oder den Projektordner als Arbeitsverzeichnis verwenden."
  )
}

laengs <- read.csv(
  "Laengsschnittdaten.csv", fileEncoding = "UTF-8",
  na.strings = c("", "NA"), stringsAsFactors = FALSE
)
zusatz <- read.csv(
  "Zusatzdaten.csv", fileEncoding = "UTF-8",
  na.strings = c("", "NA"), stringsAsFactors = FALSE
)

schluessel <- c("teilnehmerkennung", "messzeitpunkt")
benoetigte_variablen <- c(
  schluessel, "fuer_laengsschnitt_geeignet", "ernaehrungsgruppe",
  "pdq39_rohsumme", "koerpermasseindex_bmi", "levodopa_aequivalenzdosis"
)
fehlende_variablen <- setdiff(benoetigte_variablen, names(laengs))
if (length(fehlende_variablen) > 0) {
  stop("Variablen fehlen in Laengsschnittdaten.csv: ",
       paste(fehlende_variablen, collapse = ", "))
}
fehlende_schluessel <- setdiff(schluessel, names(zusatz))
if (length(fehlende_schluessel) > 0) {
  stop("Verknuepfungsvariablen fehlen in Zusatzdaten.csv: ",
       paste(fehlende_schluessel, collapse = ", "))
}

# Die Rohdatei enthaelt einen doppelten Personen-Besuchs-Schluessel (TDU_036, Folgeuntersuchung_4).
# Zuerst die dokumentierte Auswahlregel anwenden, dann erst verknuepfen.
rohschluessel <- do.call(paste, c(laengs[schluessel], sep = "\r"))
n_doppelte_rohzeilen <- sum(duplicated(rohschluessel) |
                              duplicated(rohschluessel, fromLast = TRUE))
extra_id_zusatz <- setdiff(zusatz$teilnehmerkennung, laengs$teilnehmerkennung)
laengs_geeignet <- subset(laengs, fuer_laengsschnitt_geeignet == 1)

if (anyNA(laengs_geeignet[schluessel])) {
  stop("Im ausgewaehlten Laengsschnittdatensatz fehlen Verknuepfungsschluessel.")
}
if (anyDuplicated(laengs_geeignet[schluessel])) {
  stop("Der ausgewaehlte Laengsschnittdatensatz enthaelt doppelte Personen-Besuchs-Schluessel.")
}
if (anyNA(zusatz[schluessel]) || anyDuplicated(zusatz[schluessel])) {
  stop("Zusatzdaten.csv muss je Personen-Besuchs-Schluessel genau eine Zeile enthalten.")
}

# Doppelte Nicht-Schluesselspalten (z. B. mds_updrs_teil_3) vor dem Join bereinigen
doppelte_spalten <- setdiff(intersect(names(laengs_geeignet), names(zusatz)), schluessel)
zusatz_clean <- zusatz[, setdiff(names(zusatz), doppelte_spalten), drop = FALSE]

zusatzschluessel <- do.call(paste, c(zusatz_clean[schluessel], sep = "\r"))
auswahlschluessel <- do.call(paste, c(laengs_geeignet[schluessel], sep = "\r"))
n_nicht_verknuepfte_zeilen <- sum(!auswahlschluessel %in% zusatzschluessel)
veri <- merge(
  laengs_geeignet, zusatz_clean,
  by = schluessel, all.x = TRUE, sort = FALSE
)
if (nrow(veri) != nrow(laengs_geeignet)) {
  stop("Die Verknuepfung hat die Zahl der ausgewaehlten Messungen veraendert.")
}

veri_t1 <- subset(veri, messzeitpunkt == "Ausgangsuntersuchung_1")
veri_t6 <- subset(veri, messzeitpunkt == "Folgeuntersuchung_6")
n_messungen <- nrow(veri)
n_personen <- length(unique(veri$teilnehmerkennung))
n_t1 <- nrow(veri_t1)
n_t6 <- nrow(veri_t6)
id_ohne_v5 <- setdiff(
  unique(veri$teilnehmerkennung),
  unique(veri$teilnehmerkennung[veri$besuchsnummer == 5])
)

# ==============================================================================
# FORMATIERUNGSHILFEN (Fliesstext/Tabellen vs. LaTeX-Mathemodus)
# ==============================================================================
format_zahl <- function(x, stellen = 2) {
  ifelse(is.na(x), "nicht verfügbar",
         formatC(x, format = "f", digits = stellen, decimal.mark = ","))
}
format_zahl_m <- function(x, stellen = 2) {
  ifelse(is.na(x), "\\text{n. v.}",
         formatC(x, format = "f", digits = stellen, decimal.mark = "{,}"))
}
format_p <- function(p) {
  ifelse(p < 0.001, "< 0,001",
         paste0("= ", formatC(p, format = "f", digits = 3, decimal.mark = ",")))
}
format_p_tab <- function(p) {
  ifelse(p < 0.001, "< 0,001",
         formatC(p, format = "f", digits = 3, decimal.mark = ","))
}
format_p_m <- function(p) {
  ifelse(p < 0.001, "< 0{,}001",
         paste0("= ", formatC(p, format = "f", digits = 3, decimal.mark = "{,}")))
}

# ==============================================================================
# FRAGESTELLUNG 1: Unabhaengiger Gruppenvergleich bei der Ausgangsuntersuchung
# ==============================================================================
q1_variablen <- c("ernaehrungsgruppe", "pdq39_rohsumme")
q1_data <- veri_t1[complete.cases(veri_t1[q1_variablen]), ]
q1_data$gruppe <- factor(
  q1_data$ernaehrungsgruppe,
  levels = c(0, 1),
  labels = c("Kontrollgruppe", "Glutenfreie Ernährung")
)
q1_data <- q1_data[!is.na(q1_data$gruppe), ]
q1_data$gruppe <- droplevels(q1_data$gruppe)
if (nlevels(q1_data$gruppe) != 2 || any(table(q1_data$gruppe) < 2)) {
  stop("Fragestellung 1 benoetigt mindestens zwei auswertbare Personen je Gruppe.")
}
q1_test <- t.test(pdq39_rohsumme ~ gruppe, data = q1_data)
q1_wilcox <- wilcox.test(
  pdq39_rohsumme ~ gruppe, data = q1_data, exact = FALSE
)
q1_shapiro_ctrl <- shapiro.test(q1_data$pdq39_rohsumme[q1_data$gruppe == "Kontrollgruppe"])
q1_shapiro_gf   <- shapiro.test(q1_data$pdq39_rohsumme[q1_data$gruppe == "Glutenfreie Ernährung"])

q1_gruppen <- levels(q1_data$gruppe)
q1_summary <- do.call(rbind, lapply(q1_gruppen, function(gruppe_name) {
  x <- q1_data$pdq39_rohsumme[q1_data$gruppe == gruppe_name]
  n <- length(x)
  se <- sd(x) / sqrt(n)
  q <- quantile(x, probs = c(0.25, 0.50, 0.75))
  data.frame(
    Gruppe = gruppe_name,
    n = n,
    Mittelwert = mean(x),
    SD = sd(x),
    Median = unname(q[2]),
    Q25 = unname(q[1]),
    Q75 = unname(q[3]),
    Minimum = min(x),
    Maximum = max(x),
    CI95_unten = mean(x) - qt(0.975, df = n - 1) * se,
    CI95_oben = mean(x) + qt(0.975, df = n - 1) * se,
    row.names = NULL
  )
}))
rownames(q1_summary) <- NULL

# Kompakte Tabellenversion fuer sauberen PDF-Satz ohne Seitenueberlauf
q1_summary_tab <- data.frame(
  Gruppe = q1_summary$Gruppe,
  n = q1_summary$n,
  MW_SD = paste0(format_zahl(q1_summary$Mittelwert, 2), " (", format_zahl(q1_summary$SD, 2), ")"),
  Med_IQR = paste0(format_zahl(q1_summary$Median, 2), " [",
                   format_zahl(q1_summary$Q25, 1), "; ", format_zahl(q1_summary$Q75, 1), "]"),
  Min_Max = paste0(format_zahl(q1_summary$Minimum, 0), " -- ", format_zahl(q1_summary$Maximum, 0)),
  KI_95 = paste0("[", format_zahl(q1_summary$CI95_unten, 2), "; ", format_zahl(q1_summary$CI95_oben, 2), "]"),
  row.names = NULL
)

q1_pooled_sd <- sqrt(
  ((q1_summary$n[1] - 1) * q1_summary$SD[1]^2 +
     (q1_summary$n[2] - 1) * q1_summary$SD[2]^2) /
    (sum(q1_summary$n) - 2)
)
q1_cohens_d <- (q1_summary$Mittelwert[1] - q1_summary$Mittelwert[2]) /
  q1_pooled_sd
q1_hedges_g <- (1 - 3 / (4 * sum(q1_summary$n) - 9)) * q1_cohens_d

# ==============================================================================
# FRAGESTELLUNG 2: Gepaarte BMI-Messungen derselben Personen (t1 vs. t6)
# ==============================================================================
q2_t1 <- veri_t1[, c("teilnehmerkennung", "koerpermasseindex_bmi")]
q2_t6 <- veri_t6[, c("teilnehmerkennung", "koerpermasseindex_bmi")]
names(q2_t1)[2] <- "BMI_t1"
names(q2_t6)[2] <- "BMI_t6"
q2_alle_paare <- merge(q2_t1, q2_t6, by = "teilnehmerkennung", all = FALSE, sort = FALSE)
q2_paare <- q2_alle_paare[complete.cases(q2_alle_paare[c("BMI_t1", "BMI_t6")]), ]
if (nrow(q2_paare) < 2) {
  stop("Fragestellung 2 benoetigt mindestens zwei vollstaendige BMI-Paare.")
}
q2_paare$BMI_Aenderung <- q2_paare$BMI_t6 - q2_paare$BMI_t1
q2_n_gestiegen    <- sum(q2_paare$BMI_Aenderung > 0)
q2_n_gesunken     <- sum(q2_paare$BMI_Aenderung < 0)
q2_n_unveraendert <- sum(q2_paare$BMI_Aenderung == 0)

q2_test <- t.test(q2_paare$BMI_t6, q2_paare$BMI_t1, paired = TRUE)
q2_wilcox <- wilcox.test(
  q2_paare$BMI_t6, q2_paare$BMI_t1,
  paired = TRUE, exact = FALSE
)
q2_shapiro <- shapiro.test(q2_paare$BMI_Aenderung)
q2_effekt_dz <- if (sd(q2_paare$BMI_Aenderung) > 0) {
  mean(q2_paare$BMI_Aenderung) / sd(q2_paare$BMI_Aenderung)
} else {
  NA_real_
}

q2_summary <- data.frame(
  Messzeitpunkt = c("Ausgangsuntersuchung (t1)", "Folgeuntersuchung (t6)"),
  n = nrow(q2_paare),
  Mittelwert = c(mean(q2_paare$BMI_t1), mean(q2_paare$BMI_t6)),
  SD = c(sd(q2_paare$BMI_t1), sd(q2_paare$BMI_t6)),
  Median = c(median(q2_paare$BMI_t1), median(q2_paare$BMI_t6))
)

q2_desk_zeile <- function(x, label) {
  q <- quantile(x, probs = c(0.25, 0.50, 0.75))
  data.frame(
    Messzeitpunkt = label,
    n = length(x),
    MW_SD = paste0(format_zahl(mean(x), 2), " (", format_zahl(sd(x), 2), ")"),
    Med_IQR = paste0(format_zahl(q[2], 2), " [", format_zahl(q[1], 2), "; ", format_zahl(q[3], 2), "]"),
    Min_Max = paste0(format_zahl(min(x), 2), " -- ", format_zahl(max(x), 2)),
    row.names = NULL
  )
}
q2_summary_tab <- rbind(
  q2_desk_zeile(q2_paare$BMI_t1, "Ausgangsuntersuchung (t1)"),
  q2_desk_zeile(q2_paare$BMI_t6, "Folgeuntersuchung (t6)"),
  q2_desk_zeile(q2_paare$BMI_Aenderung, "Individuelle Differenz (t6 - t1)")
)

q2_aenderung_summary <- c(
  Mittelwert = mean(q2_paare$BMI_Aenderung),
  SD = sd(q2_paare$BMI_Aenderung),
  Median = median(q2_paare$BMI_Aenderung)
)

# ==============================================================================
# FRAGESTELLUNG 3: Dosis und PDQ-39 bei t1 (Korrelation & lineare Regression)
# ==============================================================================
q3_variablen <- c("levodopa_aequivalenzdosis", "pdq39_rohsumme")
q3_data <- veri_t1[
  complete.cases(veri_t1[q3_variablen]),
  c("teilnehmerkennung", q3_variablen)
]
if (nrow(q3_data) < 3 || length(unique(q3_data$levodopa_aequivalenzdosis)) < 2) {
  stop("Fragestellung 3 benoetigt mindestens drei vollstaendige Beobachtungen und variierende Dosiswerte.")
}
q3_pearson <- cor.test(
  q3_data$levodopa_aequivalenzdosis, q3_data$pdq39_rohsumme,
  method = "pearson"
)
q3_spearman <- cor.test(
  q3_data$levodopa_aequivalenzdosis, q3_data$pdq39_rohsumme,
  method = "spearman", exact = FALSE
)
q3_modell <- lm(pdq39_rohsumme ~ levodopa_aequivalenzdosis, data = q3_data)
q3_modell_summary <- summary(q3_modell)
q3_konfidenz <- confint(q3_modell)
q3_cooks_distance <- cooks.distance(q3_modell)
q3_cook_cutoff <- 4 / (nobs(q3_modell) - length(coef(q3_modell)))
q3_influential_ids <- q3_data$teilnehmerkennung[q3_cooks_distance > q3_cook_cutoff]

# Sensitivitaetspruefung ohne Beobachtungen oberhalb der Cook-Faustregel (nur Diagnose!)
q3_sens_data <- q3_data[q3_cooks_distance <= q3_cook_cutoff, ]
q3_sens_pearson <- cor.test(
  q3_sens_data$levodopa_aequivalenzdosis, q3_sens_data$pdq39_rohsumme,
  method = "pearson"
)

# Kompakte Ergebnistabelle fuer Frage 3 (symmetrisch zu Frage 1 und 2)
q3_summary_tab <- data.frame(
  Verfahren = c(
    "Pearson-Korrelation (r)",
    "Spearman-Rangkorrelation (rho)",
    "Regression: Achsenabschnitt (b0)",
    "Regression: Steigung (b1, je mg/Tag)",
    "Bestimmtheitsmaß (R²)"
  ),
  Schaetzwert = c(
    format_zahl(unname(q3_pearson$estimate), 3),
    format_zahl(unname(q3_spearman$estimate), 3),
    format_zahl(coef(q3_modell)[1], 2),
    format_zahl(coef(q3_modell)[2], 4),
    paste0(format_zahl(q3_modell_summary$r.squared, 3), " (",
           format_zahl(100 * q3_modell_summary$r.squared, 1), "%)")
  ),
  KI_95 = c(
    paste0("[", format_zahl(q3_pearson$conf.int[1], 3), "; ",
           format_zahl(q3_pearson$conf.int[2], 3), "]"),
    "--",
    paste0("[", format_zahl(q3_konfidenz[1, 1], 2), "; ",
           format_zahl(q3_konfidenz[1, 2], 2), "]"),
    paste0("[", format_zahl(q3_konfidenz[2, 1], 4), "; ",
           format_zahl(q3_konfidenz[2, 2], 4), "]"),
    "--"
  ),
  p_Wert = c(
    format_p_tab(q3_pearson$p.value),
    format_p_tab(q3_spearman$p.value),
    format_p_tab(q3_modell_summary$coefficients[1, 4]),
    format_p_tab(q3_modell_summary$coefficients[2, 4]),
    format_p_tab(q3_modell_summary$coefficients[2, 4])
  ),
  row.names = NULL
)

# ==============================================================================
# HOLM-KORREKTUR DER DREI UNTERSUCHTEN HAUPTTESTS
# ==============================================================================
p_haupttests <- c(q1_test$p.value, q2_test$p.value, q3_pearson$p.value)
p_holm <- p.adjust(p_haupttests, method = "holm")
q1_p_holm <- unname(p_holm[1])
q2_p_holm <- unname(p_holm[2])
q3_p_holm <- unname(p_holm[3])

# ==============================================================================
# FEHLENDE WERTE (KERNVARIABLEN + GESAMTDATENSATZ-KONTEXT)
# ==============================================================================
na_variablen <- c(
  "ernaehrungsgruppe", "pdq39_rohsumme",
  "koerpermasseindex_bmi", "levodopa_aequivalenzdosis"
)
na_labels <- c(
  "Ernährungsgruppe", "PDQ-39-Rohsumme",
  "BMI (kg/m²)", "Levodopa-Äquivalenzdosis*"
)
na_gesamt <- colSums(is.na(veri[na_variablen]))
na_t1 <- colSums(is.na(veri_t1[na_variablen]))
na_tabelle <- data.frame(
  Variable = na_labels,
  Fehlend_t1 = as.integer(na_t1),
  Fehlend_gesamt = as.integer(na_gesamt),
  row.names = NULL
)
n_vars_gesamt <- ncol(veri)
n_vars_mit_na <- sum(colSums(is.na(veri)) > 0)
n_na_nmr      <- if ("nmr_glukose" %in% names(veri)) sum(is.na(veri$nmr_glukose)) else NA_integer_

antwort_tabelle <- data.frame(
  Frage = c(
    "1. PDQ-39 nach Gruppe (t1)",
    "2. BMI-Änderung (t1 vs. t6)",
    "3. Levodopa-Dosis vs. PDQ-39"
  ),
  Hauptkennwert = c(
    paste0("Diff. = ", format_zahl(unname(q1_test$estimate[1] - q1_test$estimate[2]), 2), " Pkt. (g = ", format_zahl(q1_hedges_g, 2), ")"),
    paste0("Delta = ", format_zahl(q2_test$estimate, 2), " kg/m² (dz = ", format_zahl(q2_effekt_dz, 2), ")"),
    paste0("r = ", format_zahl(unname(q3_pearson$estimate), 3), " (R² = ", format_zahl(q3_modell_summary$r.squared, 3), ")")
  ),
  p_roh = vapply(p_haupttests, format_p_tab, character(1)),
  p_Holm = vapply(p_holm, format_p_tab, character(1)),
  Antwort = ifelse(p_holm < 0.05, "signifikant", "nicht signifikant"),
  check.names = FALSE
)

# ==============================================================================
# GRAFIKFUNKTIONEN (10 ABBILDUNGEN -- IDENTISCH FUER RMD UND ZUSATZGRAFIKEN-PDF)
# ==============================================================================

# Abbildung 1: Gruppenverteilung mit Einzelwerten.
plot_q1_verteilung <- function() {
  op <- par(no.readonly = TRUE)
  on.exit(par(op))
  par(mar = c(4.3, 4.4, 2.6, 1.1), mgp = c(2.7, 0.8, 0))
  farben <- c("#5B8DB8", "#D88953")
  boxplot(
    pdq39_rohsumme ~ gruppe, data = q1_data,
    main = "PDQ-39-Rohsumme nach Ernährungsgruppe (t1)",
    xlab = "Ernährungsgruppe", ylab = "PDQ-39-Rohsumme (0-156)",
    col = farben, outline = TRUE, las = 1
  )
  set.seed(42)
  stripchart(
    pdq39_rohsumme ~ gruppe, data = q1_data,
    vertical = TRUE, method = "jitter", jitter = 0.12,
    add = TRUE, pch = 21, bg = "#FFFFFFB8", col = "#28323C", cex = 0.85
  )
}

# Abbildung 2: Gruppenmittelwerte mit separaten 95%-Konfidenzintervallen.
plot_q1_mittelwerte <- function() {
  op <- par(no.readonly = TRUE)
  on.exit(par(op))
  par(mar = c(4.3, 4.4, 2.6, 1.1), mgp = c(2.7, 0.8, 0))
  x <- seq_len(nrow(q1_summary))
  mittel <- q1_summary$Mittelwert
  unten <- q1_summary$CI95_unten
  oben <- q1_summary$CI95_oben
  farben <- c("#2F6690", "#C76D3A")
  y_range <- range(c(unten, oben))
  plot(
    x, mittel,
    xaxt = "n", xlim = c(0.6, 2.4),
    ylim = c(y_range[1] - 1.2, y_range[2] + 2.2),
    pch = 19, cex = 1.3, las = 1,
    col = farben, xlab = "Ernährungsgruppe", ylab = "Mittlere PDQ-39-Rohsumme",
    main = "Gruppenmittelwerte mit 95%-Konfidenzintervallen (t1)"
  )
  axis(1, at = x, labels = q1_summary$Gruppe)
  arrows(x, unten, x, oben, angle = 90, code = 3, length = 0.08, col = farben, lwd = 2)
  points(x, mittel, pch = 19, col = farben, cex = 1.3)
  abline(h = mean(q1_data$pdq39_rohsumme), lty = 3, col = "#666666", lwd = 1.4)
  legend("topright", legend = "Gesamtmittelwert", lty = 3, col = "#666666",
         lwd = 1.4, bty = "n", cex = 0.85)
}

# Abbildung 3: Q-Q-Diagramme der PDQ-39-Rohsummen je Gruppe.
plot_q1_qq <- function() {
  op <- par(no.readonly = TRUE)
  on.exit(par(op))
  par(mfrow = c(1, 2), mar = c(4.3, 4.2, 2.6, 1.0), mgp = c(2.7, 0.8, 0), cex.main = 0.92)
  kurz_titel <- c("Kontrollgruppe" = "Q-Q: Kontrollgruppe",
                  "Glutenfreie Ernährung" = "Q-Q: Glutenfreie Ernährung")
  for (gruppe_name in levels(q1_data$gruppe)) {
    werte <- q1_data$pdq39_rohsumme[q1_data$gruppe == gruppe_name]
    qqnorm(werte, main = kurz_titel[[gruppe_name]],
           xlab = "Theoretische Quantile", ylab = "Beobachtete Quantile",
           pch = 19, col = "#477A9E", las = 1)
    qqline(werte, col = "#A12622", lwd = 2)
  }
}

# Abbildung 4: Individuelle BMI-Verlaeufe der vollstaendigen Paare.
plot_q2_verlaeufe <- function() {
  op <- par(no.readonly = TRUE)
  on.exit(par(op))
  par(mar = c(4.3, 4.4, 2.6, 1.1), mgp = c(2.7, 0.8, 0))
  y_lim <- range(c(q2_paare$BMI_t1, q2_paare$BMI_t6))
  plot(
    c(1, 2), y_lim, type = "n",
    xlim = c(0.85, 2.15), ylim = c(y_lim[1] - 0.6, y_lim[2] + 3.6),
    xaxt = "n", las = 1,
    xlab = "Messzeitpunkt", ylab = "BMI (kg/m²)",
    main = paste0("Individuelle BMI-Verläufe (n = ", nrow(q2_paare), ")")
  )
  axis(1, at = c(1, 2), labels = c("Ausgang (t1)", "Folge (t6)"))
  for (i in seq_len(nrow(q2_paare))) {
    lines(
      c(1, 2), c(q2_paare$BMI_t1[i], q2_paare$BMI_t6[i]),
      col = adjustcolor("#5A6B7A", alpha.f = 0.38), lwd = 1
    )
  }
  points(rep(1, nrow(q2_paare)), q2_paare$BMI_t1, pch = 16,
         col = adjustcolor("#2F6690", alpha.f = 0.65))
  points(rep(2, nrow(q2_paare)), q2_paare$BMI_t6, pch = 16,
         col = adjustcolor("#C76D3A", alpha.f = 0.65))
  mittlere_werte <- c(mean(q2_paare$BMI_t1), mean(q2_paare$BMI_t6))
  lines(c(1, 2), mittlere_werte, col = "#A12622", lwd = 3)
  points(c(1, 2), mittlere_werte, pch = 18, col = "#A12622", cex = 1.4)
  legend("topleft", legend = "Gruppenmittelwert", col = "#A12622",
         lwd = 3, pch = 18, bty = "n", cex = 0.9)
}

# Abbildung 5: Verteilung der BMI-Aenderung (t6 minus t1).
plot_q2_aenderung <- function() {
  op <- par(no.readonly = TRUE)
  on.exit(par(op))
  par(mar = c(4.3, 4.4, 2.6, 1.1), mgp = c(2.7, 0.8, 0))
  h <- hist(q2_paare$BMI_Aenderung, breaks = "FD", plot = FALSE)
  plot(
    h,
    ylim = c(0, max(h$counts) * 1.18), las = 1,
    main = "Verteilung der individuellen BMI-Änderung (t6 - t1)",
    xlab = "BMI-Änderung: t6 minus t1 (kg/m²)",
    ylab = "Anzahl Personen", col = "#B7D4E8", border = "white"
  )
  abline(v = 0, col = "#333333", lwd = 2, lty = 2)
  abline(v = mean(q2_paare$BMI_Aenderung), col = "#A12622", lwd = 2)
  legend(
    "topright", legend = c("Keine Änderung (0)", "Mittlere Änderung"),
    col = c("#333333", "#A12622"), lty = c(2, 1), lwd = 2, bty = "n", cex = 0.88
  )
}

# Abbildung 6: Q-Q-Diagramm der gepaarten BMI-Differenzen.
plot_q2_qq <- function() {
  op <- par(no.readonly = TRUE)
  on.exit(par(op))
  par(mar = c(4.3, 4.4, 2.6, 1.1), mgp = c(2.7, 0.8, 0))
  qqnorm(
    q2_paare$BMI_Aenderung, pch = 19, col = "#477A9E", las = 1,
    xlab = "Theoretische Quantile", ylab = "Beobachtete Quantile",
    main = "Q-Q-Plot der BMI-Differenzen (t6 - t1)"
  )
  qqline(q2_paare$BMI_Aenderung, col = "#A12622", lwd = 2)
}

# Abbildung 7: Dosis-PDQ-Zusammenhang mit linearer Schaetzung und LOESS-Kurve.
plot_q3_zusammenhang <- function() {
  op <- par(no.readonly = TRUE)
  on.exit(par(op))
  par(mar = c(4.3, 4.4, 2.6, 1.1), mgp = c(2.7, 0.8, 0))
  x <- q3_data$levodopa_aequivalenzdosis
  y <- q3_data$pdq39_rohsumme
  x_seq <- seq(min(x), max(x), length.out = 120)
  vorhersage <- predict(
    q3_modell,
    newdata = data.frame(levodopa_aequivalenzdosis = x_seq),
    interval = "confidence"
  )
  plot(
    x, y, type = "n", las = 1,
    xlab = "Levodopa-Äquivalenzdosis (mg/Tag*)",
    ylab = "PDQ-39-Rohsumme (0-156)",
    main = "Levodopa-Dosis und PDQ-39 bei t1"
  )
  polygon(
    c(x_seq, rev(x_seq)),
    c(vorhersage[, "lwr"], rev(vorhersage[, "upr"])),
    col = adjustcolor("#2F6690", alpha.f = 0.18), border = NA
  )
  points(x, y, pch = 21, bg = "#6FA3C8", col = "#24445D")
  lines(x_seq, vorhersage[, "fit"], col = "#2F6690", lwd = 2)
  lines(lowess(x, y), col = "#C76D3A", lwd = 2, lty = 2)
  legend(
    "topleft",
    legend = c("Einzelmessungen", "Lineare Regression (95%-KI)", "LOESS-Trend"),
    pch = c(21, NA, NA), pt.bg = c("#6FA3C8", NA, NA),
    lty = c(NA, 1, 2), col = c("#24445D", "#2F6690", "#C76D3A"),
    lwd = c(NA, 2, 2), bty = "n", cex = 0.82
  )
}

# Abbildung 8: Residuenkontrolle fuer das lineare Modell.
plot_q3_residuen <- function() {
  op <- par(no.readonly = TRUE)
  on.exit(par(op))
  par(mar = c(4.3, 4.4, 2.6, 1.1), mgp = c(2.7, 0.8, 0))
  plot(
    fitted(q3_modell), residuals(q3_modell),
    pch = 21, bg = "#A8C8DC", col = "#24445D", las = 1,
    xlab = "Vom Modell geschätzte PDQ-39-Rohsumme",
    ylab = "Residuum", main = "Residuen gegen geschätzte Werte"
  )
  abline(h = 0, col = "#A12622", lwd = 2, lty = 2)
  lines(lowess(fitted(q3_modell), residuals(q3_modell)), col = "#2F6690", lwd = 2)
}

# Abbildung 9: Normalitaetsdiagnostik der Regressionsresiduen.
plot_q3_qq <- function() {
  op <- par(no.readonly = TRUE)
  on.exit(par(op))
  par(mar = c(4.3, 4.4, 2.6, 1.1), mgp = c(2.7, 0.8, 0))
  qqnorm(
    residuals(q3_modell), pch = 19, col = "#477A9E", las = 1,
    xlab = "Theoretische Quantile", ylab = "Beobachtete Quantile",
    main = "Q-Q-Plot der Regressionsresiduen"
  )
  qqline(residuals(q3_modell), col = "#A12622", lwd = 2)
}

# Abbildung 10: Cook-Distanzen fuer einflussreiche Beobachtungen.
# Die Linie 4/(n-p) ist eine Faustregel und kein Ausschlusskriterium.
plot_q3_einfluss <- function() {
  op <- par(no.readonly = TRUE)
  on.exit(par(op))
  par(mar = c(4.3, 4.4, 2.6, 1.1), mgp = c(2.7, 0.8, 0))
  y_max <- max(q3_cooks_distance, q3_cook_cutoff, na.rm = TRUE) * 1.24
  plot(
    q3_cooks_distance, type = "h", lwd = 2, col = "#477A9E",
    ylim = c(0, y_max), las = 1,
    xlab = "Beobachtung (Index)", ylab = "Cook-Distanz",
    main = "Einflussdiagnostik des Regressionsmodells"
  )
  abline(h = q3_cook_cutoff, col = "#A12622", lty = 2, lwd = 2)
  if (length(q3_influential_ids) > 0) {
    idx <- which(q3_cooks_distance > q3_cook_cutoff)
    text(idx, q3_cooks_distance[idx], labels = q3_influential_ids,
         pos = 3, cex = 0.72, xpd = TRUE)
  }
  legend("topleft",
         legend = paste0("Faustregel 4/(n-p) = ", format_zahl(q3_cook_cutoff, 3)),
         col = "#A12622", lty = 2, lwd = 2, bty = "n", cex = 0.82)
}
