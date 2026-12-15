# GFREEPARK: drei Fragestellungen mit Ergebnistabellen und zehn Grafiken.
# In RStudio zuerst GFREEPARK_Datenpaket.Rproj oeffnen, dann dieses Skript
# ausfuehren. Das Arbeitsverzeichnis muss der Projektordner mit den CSVs sein.

if (!file.exists("Laengsschnittdaten.csv")) {
  stop("Bitte zuerst GFREEPARK_Datenpaket.Rproj oeffnen oder den Projektordner als Arbeitsverzeichnis setzen.")
}
source("analysis_core.R", encoding = "UTF-8")

cat("\nGFREEPARK -- Datenueberblick\n")
cat("Ausgewaehlte Messungen:", n_messungen, "\n")
cat("Personen:", n_personen, "\n")
cat("Doppelte Rohzeilen mit Personen-Besuchs-Schluessel:", n_doppelte_rohzeilen, "\n")
cat("Nur in Zusatzdaten enthaltene Kennung:", paste(extra_id_zusatz, collapse = ", "), "\n")
cat("Ausgewaehlte Zeilen ohne passenden Zusatzdatensatz:", n_nicht_verknuepfte_zeilen, "\n")
cat("Ausgangsmessungen t1:", n_t1, " | Folgemessungen t6:", n_t6, "\n")

cat("\nFRAGE 1 -- PDQ-39 nach Ernaehrungsgruppe (t1)\n")
print(q1_summary, row.names = FALSE)
cat("Welch-t-Test (Kontrolle minus glutenfreie Gruppe):\n")
print(q1_test)
cat("Hedges' g:", format_zahl(q1_hedges_g, 2), "\n")
cat("Shapiro-Wilk (Kontrolle / Glutenfrei, nur Diagnose):",
    format_zahl(q1_shapiro_ctrl$p.value, 3), "/",
    format_zahl(q1_shapiro_gf$p.value, 3), "\n")
cat("Wilcoxon-Rangsummentest als Sensitivitaetsanalyse:\n")
print(q1_wilcox)

cat("\nFRAGE 2 -- BMI-Aenderung (t6 minus t1)\n")
print(q2_summary_tab, row.names = FALSE)
cat("Vollstaendige BMI-Paare:", nrow(q2_paare), "von", nrow(q2_alle_paare), "\n")
cat("Richtung (gesunken / gestiegen / unveraendert):",
    q2_n_gesunken, "/", q2_n_gestiegen, "/", q2_n_unveraendert, "\n")
cat("Gepaarter t-Test:\n")
print(q2_test)
cat("Wilcoxon-Sensitivitaetsanalyse:\n")
print(q2_wilcox)
cat("Standardisierte mittlere Aenderung dz:", format_zahl(q2_effekt_dz, 2), "\n")
cat("Shapiro-Wilk-Test der BMI-Differenzen (nur Diagnose):\n")
print(q2_shapiro)

cat("\nFRAGE 3 -- Levodopa-Dosis und PDQ-39 (t1)\n")
cat("Vollstaendige Beobachtungen:", nrow(q3_data), "\n")
print(q3_summary_tab, row.names = FALSE)
cat("Cook-Distanz Faustregel 4/(n-p):", format_zahl(q3_cook_cutoff, 3), "\n")
cat("Beobachtungen oberhalb der Faustregel (nicht automatisch ausgeschlossen):\n")
print(q3_influential_ids)
cat("Diagnostische Sensitivitaetspruefung ohne diese 5 Faelle (n =", nrow(q3_sens_data), "):",
    "r =", format_zahl(unname(q3_sens_pearson$estimate), 3),
    "| p", format_p(q3_sens_pearson$p.value), "\n")

cat("\nHOLM-KORREKTUR DER DREI UNTERSUCHTEN HAUPTTESTS\n")
print(antwort_tabelle, row.names = FALSE)

cat("\nFEHLENDE WERTE (KERNVARIABLEN)\n")
print(na_tabelle, row.names = FALSE)

# Die zehn Seiten enthalten Ergebnisdarstellungen und diagnostische Grafiken.
grafikdatei <- file.path(getwd(), "GFREEPARK_zusatzgrafiken.pdf")
grafik_pdf <- if (isTRUE(capabilities("cairo"))) grDevices::cairo_pdf else grDevices::pdf
grafik_pdf(grafikdatei, width = 8.5, height = 6.2, onefile = TRUE)
tryCatch({
  plot_q1_verteilung()
  plot_q1_mittelwerte()
  plot_q1_qq()
  plot_q2_verlaeufe()
  plot_q2_aenderung()
  plot_q2_qq()
  plot_q3_zusammenhang()
  plot_q3_residuen()
  plot_q3_qq()
  plot_q3_einfluss()
}, finally = dev.off())
cat("\nDie zehn Zusatzgrafiken wurden gespeichert unter:\n", grafikdatei, "\n")
