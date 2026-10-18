# 1. Pakete und Daten laden
library(tidyverse)
library(quanteda)
library(lubridate)

# Annahme: Ihre Daten und das Wörterbuch liegen in einem Unterordner "data"
data_articles <- read_csv("data/food_industry_articles.csv")
crisis_df <- read_csv("data/crisis_keywords_init.csv")

# Die Liste erstellen. Wir referenzieren explizit den Data Frame in der split() Funktion.
crisis_list <- crisis_df |>
  split(f = crisis_df$Main_Category) |>
  map(~ .x |> split(f = .x$Primary_Theme) |> map(~ .$Keyword))

# Die erstellte Liste in ein quanteda dictionary-Objekt umwandeln
crisis_dict <- dictionary(crisis_list)

# 3. Robustes Daten-Cleaning (unverändert)
data_articles <- data_articles |>
  distinct(headline, body, .keep_all = TRUE) |>
  filter(!is.na(body) & body != "") |>
  mutate(temp_id = row_number()) |>
  mutate(date = suppressWarnings(as_date(parse_date_time(date, orders = c("ymd HMS", "mdy", "mdy HMS", "ymd", "dmy"))))) |>
  mutate(source = if_else(is.na(date), NA_character_, source)) |>
  mutate(doc_id = if_else(
    is.na(date),
    str_c("ART_NODATE_", temp_id),
    str_c("ART_", format(date, "%Y%m%d"), "_", temp_id)
  )) |>
  select(-temp_id)

# 4. Einzelnen, vollständigen Corpus erstellen (unverändert)
corpus_full <- corpus(data_articles, docid_field = "doc_id", text_field = "body")

# 5. Dokumente mit Keywords identifizieren (unverändert)
toks_full <- tokens(corpus_full, remove_punct = TRUE, remove_symbols = TRUE) |>
  tokens_tolower()

dfm_keywords <- dfm(toks_full) |>
  dfm_select(pattern = crisis_dict, valuetype = "glob")

target_docnames <- docnames(dfm_keywords[rowSums(dfm_keywords) > 0, ])

# 6. Corpus aufteilen 
corpus_target <- corpus_full[docnames(corpus_full) %in% target_docnames]
corpus_reference <- corpus_full[!docnames(corpus_full) %in% target_docnames]

# 7. Ergebnis validieren (unverändert)
print(paste("Gesamtzahl der Artikel:", ndoc(corpus_full)))
print(paste("Dokumente im Target Corpus:", ndoc(corpus_target)))
print(paste("Dokumente im Reference Corpus:", ndoc(corpus_reference)))

# Führen Sie diesen Code-Schnipsel nach Schritt 5 Ihres letzten Skripts aus
# (nachdem 'dfm_keywords' erstellt wurde)

# Konvertiert die DFM in einen Tidy-Data-Frame
keyword_hits <- dfm_keywords |>
  quanteda::convert(to = "data.frame") |>
  # Pivot von Wide zu Long Format
  pivot_longer(-doc_id, names_to = "keyword", values_to = "count") |>
  # Nur Treffer behalten
  filter(count > 0)

# Berechnet die Dokumentenfrequenz pro Keyword
keyword_doc_freq <- keyword_hits |>
  group_by(keyword) |>
  summarise(document_frequency = n()) |>
  arrange(desc(document_frequency))

# Zeigt die Top 15 häufigsten Keywords an
print(keyword_doc_freq, n = 15)


# 2. Wörterbuch-Objekt erstellen
crisis_df_distinct <- crisis_df |>
  distinct(Main_Category, Primary_Theme, Keyword)
crisis_list <- crisis_df_distinct |>
  split(f = crisis_df_distinct$Main_Category) |>
  map(~ .x |> split(f = .x$Primary_Theme) |> map(~ .$Keyword))
crisis_dict <- dictionary(crisis_list)

# 3. Daten-Cleaning (unverändert)
data_articles <- data_articles |>
  distinct(headline, body, .keep_all = TRUE) |>
  filter(!is.na(body) & body != "") |>
  mutate(temp_id = row_number()) |>
  mutate(date = suppressWarnings(as_date(parse_date_time(date, orders = c("ymd HMS", "mdy", "mdy HMS", "ymd", "dmy"))))) |>
  mutate(source = if_else(is.na(date), NA_character_, source)) |>
  mutate(doc_id = if_else(
    is.na(date),
    str_c("ART_NODATE_", temp_id),
    str_c("ART_", format(date, "%Y%m%d"), "_", temp_id)
  )) |>
  select(-temp_id)

# 4. Einzelnen, vollständigen Corpus und Tokens erstellen
corpus_full <- corpus(data_articles, docid_field = "doc_id", text_field = "body")
toks_full <- tokens(corpus_full, remove_punct = TRUE, remove_symbols = TRUE) |>
  tokens_tolower()

# 5. Dokumente für jede Hauptkategorie getrennt identifizieren
# Dokumentennamen für "Scandal"
scandal_docnames <- dfm(toks_full) |>
  dfm_select(pattern = crisis_dict["Scandal"], valuetype = "glob") |>
  dfm_subset(rowSums(dfm(.)) > 0) |>
  docnames()

# Dokumentennamen für "Disaster"
disaster_docnames <- dfm(toks_full) |>
  dfm_select(pattern = crisis_dict["Disaster"], valuetype = "glob") |>
  dfm_subset(rowSums(dfm(.)) > 0) |>
  docnames()

# 6. Verschiedene Korpus- und Daten-Paare für Analysen erstellen
# Paar 1: Scandal vs. alles, was kein Scandal ist
corpus_scandal <- corpus_full[docnames(corpus_full) %in% scandal_docnames]
data_scandal <- data_articles |> filter(doc_id %in% scandal_docnames)

corpus_not_scandal <- corpus_full[!docnames(corpus_full) %in% scandal_docnames]
data_not_scandal <- data_articles |> filter(!doc_id %in% scandal_docnames)

# Paar 2: Disaster vs. alles, was kein Disaster ist
corpus_disaster <- corpus_full[docnames(corpus_full) %in% disaster_docnames]
data_disaster <- data_articles |> filter(doc_id %in% disaster_docnames)

corpus_not_disaster <- corpus_full[!docnames(corpus_full) %in% disaster_docnames]
data_not_disaster <- data_articles |> filter(!doc_id %in% disaster_docnames)

# Paar 3 (besonders interessant): Direkter Vergleich Scandal vs. Disaster
# Hier nehmen wir nur Dokumente, die exklusiv einer Kategorie angehören
exclusive_scandal_docs <- setdiff(scandal_docnames, disaster_docnames)
exclusive_disaster_docs <- setdiff(disaster_docnames, scandal_docnames)

corpus_scandal_exclusive <- corpus_full[docnames(corpus_full) %in% exclusive_scandal_docs]
corpus_disaster_exclusive <- corpus_full[docnames(corpus_full) %in% exclusive_disaster_docs]

# 7. Ergebnisse ausgeben
print("--- Analysepaar 1: Scandal vs. Not Scandal ---")
print(paste("Scandal Docs:", ndoc(corpus_scandal)))
print(paste("Not Scandal Docs:", ndoc(corpus_not_scandal)))

print("--- Analysepaar 3: Exclusive Scandal vs. Exclusive Disaster ---")
print(paste("Exclusive Scandal Docs:", ndoc(corpus_scandal_exclusive)))
print(paste("Exclusive Disaster Docs:", ndoc(corpus_disaster_exclusive)))

