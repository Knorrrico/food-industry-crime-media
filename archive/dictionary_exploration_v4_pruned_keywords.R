# 1. Pakete und Daten laden
library(tidyverse)
library(quanteda)
library(lubridate)



# Definieren Sie die Liste der zu entfernenden, zu allgemeinen Keywords
keywords_to_remove <- c(
  "ban*", "pressure", "campaign*", 
  "inflation", "war", "waste", "logistic*", "fire", "influenc*",
  "violence", "conflict*", "donat*", "sanction*"
)

# Annahme: Ihre Daten und das Wörterbuch liegen in einem Unterordner "data"
data_articles <- read_csv("data/food_industry_articles.csv")
crisis_df <- read_csv("data/crisis_keywords_init.csv")

crisis_df <- crisis_df |>
  filter(!Keyword %in% keywords_to_remove)

# Die Liste erstellen. Wir referenzieren explizit den Data Frame in der split() Funktion.
crisis_list <- crisis_df |>
  split(f = crisis_df$Main_Category) |>
  map(~ .x |> split(f = .x$Primary_Theme) |> map(~ .$Keyword))

# Die erstellte Liste in ein quanteda dictionary-Objekt umwandeln
crisis_dict <- dictionary(crisis_list)

# --- Ab hier läuft das Skript wie zuvor, aber mit dem präziseren Wörterbuch ---

# 3. Daten-Cleaning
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
dfm_scandal <- dfm(toks_full) |>
  dfm_select(pattern = crisis_dict["Scandal"], valuetype = "glob")
scandal_docnames <- docnames(dfm_scandal[rowSums(dfm_scandal) > 0, ])

# 6. Ergebnisse ausgeben
corpus_scandal <- corpus_full[docnames(corpus_full) %in% scandal_docnames]
corpus_not_scandal <- corpus_full[!docnames(corpus_full) %in% scandal_docnames]
print("--- Ergebnisse mit gefiltertem Wörterbuch ---")
print(paste("Anzahl entfernter Keywords:", length(keywords_to_remove)))
print(paste("Verbleibende Keywords im Wörterbuch:", nrow(crisis_df)))
print("--- Analysepaar 1: Scandal vs. Not Scandal ---")
print(paste("Scandal Docs:", ndoc(corpus_scandal)))
print(paste("Not Scandal Docs:", ndoc(corpus_not_scandal)))


---



# 1. Pakete laden
library(quanteda)
library(quanteda.textstats)
library(quanteda.textplots)
library(ggplot2)

# 2. Korpora für die Analyse vorbereiten
docvars(corpus_scandal, "corpus_group") <- "Scandal"
docvars(corpus_not_scandal, "corpus_group") <- "Reference"

corpus_combined <- corpus_scandal + corpus_not_scandal

# 3. DFM erstellen und Preprocessing
dfm_combined <- tokens(corpus_combined,
                       remove_punct = TRUE,
                       remove_symbols = TRUE,
                       remove_numbers = TRUE,
                       remove_url = TRUE) |>
  tokens_tolower() |>
  tokens_remove(pattern = stopwords("en")) |>
  dfm()

# 4. DFM nach Gruppen zusammenfassen (DER ENTSCHEIDENDE SCHRITT)
# Wir fassen die DFM zu zwei "Dokumenten" (Zeilen) zusammen: "Scandal" und "Reference"
dfm_grouped <- dfm_group(dfm_combined, groups = "corpus_group")

# 5. Keyness-Analyse auf der gruppierten DFM durchführen
# Jetzt kann die Funktion die Zeile "Scandal" als Ziel finden
keyness_result <- textstat_keyness(dfm_grouped,
                                   target = "Scandal",
                                   measure = "chi2")

# 6. Ergebnisse visualisieren
textplot_keyness(keyness_result)

keyness_scandal_top20 <- head(keyness_result, 20)

ggplot(keyness_scandal_top20, aes(x = reorder(feature, chi2), y = chi2)) +
  geom_col(fill = "#2c7fb8") +
  coord_flip() +
  labs(
    x = "Keyword",
    y = "Keyness (Chi-Quadrat-Wert)",
    title = "Top 20 charakteristische Keywords im Skandal-Korpus"
  ) +
  theme_minimal()

# 2. DFM aus dem Skandal-Korpus erstellen
# Annahme: Das Objekt 'corpus_scandal' existiert aus den vorherigen Schritten
# Wir wenden das gleiche Preprocessing an wie bei der Keyness-Analyse
dfm_scandal <- tokens(corpus_scandal,
                      remove_punct = TRUE,
                      remove_symbols = TRUE,
                      remove_numbers = TRUE,
                      remove_url = TRUE) |>
  tokens_tolower() |>
  tokens_remove(pattern = stopwords("en")) |>
  dfm()

# 3. Funktion zur Visualisierung definieren (Ihre bereitgestellte Funktion)
plot_term_over_time <- function(dfm_corpus, keyword) {
  
  # Gruppieren der DFM nach Monat
  dfm_by_month <- dfm_group(dfm_corpus,
                            groups = format(as.Date(docvars(dfm_corpus, "date")), "%Y-%m"))
  
  # Extrahieren der Frequenz des Keywords über die Zeit
  token_frequency_over_time <- dfm_by_month[, keyword]
  
  # Konvertieren in einen Data Frame für ggplot
  token_freq_df <- convert(token_frequency_over_time, to = "data.frame")
  
  # Konvertieren der doc_id (z.B. "2022-01") zurück in ein Datumsformat
  token_freq_df$doc_id <- as.Date(paste0(token_freq_df$doc_id, "-01"), format = "%Y-%m-%d")
  
  # Erstellen des Plots
  ggplot(token_freq_df, aes(x = doc_id, y = .data[[keyword]], group = 1)) +
    geom_line(color = "grey", alpha = 0.8) +
    geom_smooth(method = "loess", se = FALSE, color = "#e41a1c", span = 0.2) +
    labs(
      title = paste("Häufigkeit des Begriffs '", keyword, "' im Zeitverlauf", sep = ""),
      subtitle = "Innerhalb des Skandal-Korpus",
      x = "Datum",
      y = "Absolute Häufigkeit pro Monat"
    ) +
    theme_minimal(base_size = 14) +
    scale_x_date(date_labels = "%b %Y", date_breaks = "1 year") +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1),
      plot.title = element_text(hjust = 0.5, face = "bold"),
      plot.subtitle = element_text(hjust = 0.5)
    )
}

# 4. Funktion aufrufen, um den Plot zu erstellen
plot_term_over_time(dfm_scandal, "scandal")


---
  
# 1. Pakete laden
library(quanteda)
library(tidyverse)

# 2. Externe Referenzdaten laden
# Annahme: Ihre Referenztexte sind in einer CSV-Datei.
# Passen Sie den Dateipfad an Ihre Datei an.
data_external_news <- read_csv("data/reconstructed_articles_with_counts_dynamic.csv")

# 3. Referenzkorpus erstellen und prozessieren
# Erstellen eines quanteda-Korpus. Die Textspalte ist "full_text".
corpus_external_news <- corpus(data_external_news, text_field = "full_text")

# Anwenden der exakt gleichen Preprocessing-Schritte wie bei Ihren Zieldaten
dfm_external_news <- tokens(corpus_external_news,
                            remove_punct = TRUE,
                            remove_symbols = TRUE,
                            remove_numbers = TRUE,
                            remove_url = TRUE) |>
  tokens_tolower() |>
  tokens_remove(pattern = stopwords("en")) |>
  dfm()

# 4. Prozessierte DFM zur Wiederverwendung speichern
# Wir speichern das fertige DFM-Objekt. So müssen Sie diesen Schritt nur einmal ausführen.
write_rds(dfm_external_news, "data/dfm_external_news.rds")

# 5. Bestätigung
print("Die externe Referenz-DFM wurde erfolgreich erstellt und als 'dfm_external_news.rds' gespeichert.")
print(dfm_external_news)



---
  
# 1. Pakete laden
library(quanteda)
library(quanteda.textstats)
library(quanteda.textplots)
library(tidyverse)

# 2. Daten laden
# Annahme: Korpora 'corpus_scandal', 'corpus_disaster', 'corpus_not_scandal' sind im Environment
# Annahme: Ihr externer Referenzkorpus ist eine DFM, die in einer .rds Datei gespeichert ist
dfm_external_news <- read_rds("dfm_external_news.rds")

# --- TIER 1: Thematic Keyness (Food Industry vs. General News) ---

dfm_food_industry <- tokens(corpus_full, remove_punct = TRUE, remove_symbols = TRUE, remove_numbers = TRUE, remove_url = TRUE) |>
  tokens_tolower() |>
  tokens_remove(pattern = stopwords("en")) |>
  dfm()

features_tier1 <- intersect(featnames(dfm_food_industry), featnames(dfm_external_news))
dfm_food_industry_grp <- dfm_group(dfm_match(dfm_food_industry, features = features_tier1))
dfm_external_grp <- dfm_group(dfm_match(dfm_external_news, features = features_tier1))

dfm_keyness_tier1 <- rbind(dfm_food_industry_grp, dfm_external_grp)
docnames(dfm_keyness_tier1) <- c("Food_Industry", "External_News")
keyness_tier1 <- textstat_keyness(dfm_keyness_tier1, target = "Food_Industry")


# --- TIER 2: Crisis Keyness (Crisis vs. Non-Crisis Food News) ---
corpus_crisis <- corpus_scandal + corpus_disaster
docvars(corpus_crisis, "corpus_group") <- "Crisis"
docvars(corpus_not_scandal, "corpus_group") <- "Reference"
corpus_combined_tier2 <- corpus_crisis + corpus_not_scandal

dfm_combined_tier2 <- tokens(corpus_combined_tier2, remove_punct = TRUE, remove_symbols = TRUE, remove_numbers = TRUE, remove_url = TRUE) |>
  tokens_tolower() |>
  tokens_remove(pattern = stopwords("en")) |>
  dfm()

dfm_grouped_tier2 <- dfm_group(dfm_combined_tier2, groups = docvars(dfm_combined_tier2, "corpus_group"))
keyness_tier2 <- textstat_keyness(dfm_grouped_tier2, target = "Crisis")


# --- TIER 3: Typological Keyness (Scandal vs. Disaster) ---
docvars(corpus_scandal, "type") <- "Scandal"
docvars(corpus_disaster, "type") <- "Disaster"
corpus_combined_tier3 <- corpus_scandal + corpus_disaster

dfm_combined_tier3 <- tokens(corpus_combined_tier3, remove_punct = TRUE, remove_symbols = TRUE, remove_numbers = TRUE, remove_url = TRUE) |>
  tokens_tolower() |>
  tokens_remove(pattern = stopwords("en")) |>
  dfm()

dfm_grouped_tier3 <- dfm_group(dfm_combined_tier3, groups = docvars(dfm_combined_tier3, "type"))
keyness_tier3 <- textstat_keyness(dfm_grouped_tier3, target = "Scandal")


# --- Visualisierung der Ergebnisse ---
print("--- TIER 1: Food Industry vs. General News ---")
textplot_keyness(keyness_tier1)
print("--- TIER 2: Crisis vs. Non-Crisis Food News ---")
textplot_keyness(keyness_tier2)
print("--- TIER 3: Scandal vs. Disaster News ---")
textplot_keyness(keyness_tier3)