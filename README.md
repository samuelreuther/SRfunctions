# SRfunctions

R-Paket mit 40 SR_-Funktionen für Datenaufbereitung, Feature Engineering und Plots im ML-Workflow.

**Status:** aktiv

## Überblick

**Ablauf:** `data.frame` → `SR_*-Funktion (Aufbereitung, Prüfung, Plot)` → `bereinigter data.frame oder ggplot`

Das Paket sammelt Funktionen, die in vielen Analyse- und Modellierungsprojekten wiederkehren. Dazu gehören Feature Engineering (neue Spalten aus Zahlen, Faktoren und Datumswerten), das Ersetzen fehlender Werte (NA), Prüfplots und kleine Hilfsfunktionen für RStudio und Dateien. `SR_feat_eng_numeric`, `SR_feat_eng_factors`, `SR_replace_NA_median` und `SR_replace_NA_modus` nehmen mit `use_other_df` einen zweiten Datensatz entgegen. So berechnen sie Kennzahlen auf den Trainingsdaten und wenden sie auf Testdaten an, ohne Information aus den Testdaten zu nutzen. Alle exportierten Funktionen tragen das Präfix `SR_`. Die Pakete `ADWHutilities` und `SRxgboost` importieren `SRfunctions`.

## Inhalt

Alle Funktionen liegen in `R/` (eine Datei je Funktion), Tests in `tests/testthat/`, Vignette in `vignettes/Vignette.Rmd`.

| Datei / Funktion | Thema | Eingabe → Ausgabe |
|---|---|---|
| `SR_feat_eng_numeric`, `SR_feat_eng_factors`, `SR_feat_eng_date`, `SR_feat_eng_rows` | Feature Engineering je Spaltentyp und Zeile | `data.frame` → `data.frame` mit abgeleiteten Spalten |
| `SR_replace_NA_median`, `SR_replace_NA_modus`, `SR_omit_non_regular_values` | Fehlende und irreguläre Werte | `data.frame` → `data.frame` (Hilfsspalte `<Spalte>_NA` markiert ersetzte Zeilen) |
| `SR_remove_column_with_unique_value`, `SR_max_nchar_per_column`, `SR_labeller_function`, `SR_search_variables` | Spalten prüfen, beschriften, suchen | `data.frame` → `data.frame` oder Konsolenausgabe |
| `SR_univariate_analysis`, `SR_visualize_df`, `SR_view` | Datenübersicht und maskierte Vorschau | `data.frame` → Konsolenausgabe oder Plots |
| `SR_NA_plot`, `SR_correlation_plot`, `SR_mosaicplot` | Plots zu NA, Korrelation, Mosaik | `data.frame` → Plot |
| `SR_plot_y_by_x`, `SR_plot_avg_and_count_per_group`, `SR_plot_true_y_VS_predicted_y` | Zielgröße und Prognose plotten | `data.frame` → `ggplot` |
| `SR_join_check` | Join-Ergebnis prüfen | zwei `data.frame` → Konsolenausgabe |
| `SR_is_date`, `SR_is_number`, `SR_modus`, `SR_difftime_years`, `SR_end_of_month`, `SR_time_to_numeric`, `SR_trim_text`, `SR_replace_umlaute` | Typ-, Datums- und Textfunktionen | Vektor → Vektor |
| `SR_backup_files`, `SR_clean_sandbox`, `SR_compare_excel_files`, `SR_update_gitignore` | Dateien sichern, aufräumen, vergleichen | Ordner oder Dateien → Dateien oder Meldung |
| `SR_memory_usage`, `SR_rm_from_env`, `SR_get_rstudio_jobs` | R-Umgebung und RStudio-Jobs | R-Session → Tabelle oder Aufräumen |
| `SR_open_github`, `SR_open_folder_in_explorer`, `SR_open_folder_in_pane`, `SR_show_project_folder_in_new_window` | Ordner und Repo öffnen | Pfad → geöffnetes Fenster oder Pane |
| `%>%` (`utils-pipe.R`) | Pipe-Operator (aus magrittr) | Ausdruck → Ausdruck |

Die Dateien `R/SR_anomaly_detection-.R`, `R/SR_plot_one_way-.R`, `R/SR_plot_two_way-.R`, `R/SR_replace_NA_RF-.R` und `R/SR_select_variables_interactively-.R` (Endung `-.R`) stehen nicht im `NAMESPACE`. Das Paket exportiert sie nicht.

## Output

Das Paket legt keine Datenbestände an. Es liefert Funktionen (Seiteneffekte: `SR_backup_files` kopiert Dateien, `SR_clean_sandbox` schreibt einen Zeitstempel).

| Ort | Inhalt | Verwendet in | Historie |
|---|---|---|---|
| Repo `Libraries/SRfunctions` (`NAMESPACE`) | 40 exportierte `SR_`-Funktionen und die Pipe `%>%` | `Libraries/ADWHutilities`, `Libraries/SRxgboost` (je `Imports` in `DESCRIPTION`), `Vertrieb_Marketing/Lead_Scoring`, `Datenmanagement/Testing_ADWH_data`, `Reporting/Performance_Cockpit`, `Datenmanagement/UDL_Code` und weitere Projekte unter `sandbox` (Trefferliste ungeprüft auf Vollständigkeit) | von 2020-03 bis 2026-11 (Commits), aktuelle Version 0.6.0 |
| `Libraries/SRfunctions_0.6.0.tar.gz` | gebautes Paket Version 0.6.0 zur lokalen Installation | `install.packages(...)`, siehe Details | nur aktueller Stand |
| `/home/sandbox/sandbox/Functions/.last_cleanup.rds` | Zeitstempel des letzten Aufrufs von `SR_clean_sandbox` (fester Pfad im Code) | `SR_clean_sandbox` | ungeprüft |

## Dokumentation

- Repository: https://github.com/samuelreuther/SRfunctions

## Ansprechpartner

Samuel Reuther

## Details

<!-- README.md is generated from README.Rmd. Please edit that file -->

The goal of SRfunctions is to collect several repeatedly used functions
for data preparation and Machine Learning modeling.

## Installation

You can install the released version of SRfunctions from
[GitHub](https://github.com/) with:

``` r
# install.packages("devtools")
devtools::install_github("samuelreuther/SRfunctions")

install.packages("/home/sandbox/sandbox/Libraries/SRfunctions_0.6.0.tar.gz",
                 repos = NULL, type = "source", dependencies = TRUE, build_vignettes = TRUE)
```
