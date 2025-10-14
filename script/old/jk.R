# 1. PAKETE LADEN
library(data.table)
library(purrr)
library(stringr)

# 2. DATEN-VERZEICHNIS DEFINIEREN
data_path <- "data/LC_reference/"

# 3. DATEIEN MUSTERBASIERT IDENTIFIZIEREN
sentence_files <- list.files(path = data_path, pattern = "-sentences\\.txt$", full.names = TRUE)
dataset_ids <- str_remove(basename(sentence_files), "-sentences\\.txt$")

# 4. FUNKTION ZUM LADEN UND VORVERARBEITEN EINES DATENSATZES
load_and_process_data <- function(id, path) {
  
  # Dateipfade für den spezifischen Datensatz dynamisch erstellen
  paths <- list(
    sentences = file.path(path, paste0(id, "-sentences.txt")),
    sources   = file.path(path, paste0(id, "-sources.txt")),
    links     = file.path(path, paste0(id, "-inv_so.txt"))
  )
  
  # Daten laden
  sentences_dt <- fread(paths$sentences, col.names = c("sentence_id", "sentence_text"), sep = "\t", quote = "")
  sources_dt   <- fread(paths$sources,   col.names = c("source_id", "url", "date"),      sep = "\t", quote = "")
  links_dt     <- fread(paths$links,     col.names = c("source_id", "sentence_id"),     sep = "\t", quote = "")
  
  # IDs mit dem eindeutigen `dataset_id` präfixen, um Kollisionen zu vermeiden
  sentences_dt[, sentence_id := paste(id, sentence_id, sep = "_")]
  sources_dt[,   source_id   := paste(id, source_id,   sep = "_")]
  links_dt[,     sentence_id := paste(id, sentence_id, sep = "_")]
  links_dt[,     source_id   := paste(id, source_id,   sep = "_")]
  
  # Daten mergen
  setkey(sentences_dt, sentence_id)
  setkey(links_dt, sentence_id)
  merged_dt <- sentences_dt[links_dt]
  
  setkey(sources_dt, source_id)
  setkey(merged_dt, source_id)
  full_dt <- sources_dt[merged_dt]
  
  return(full_dt)
}

# 5. ALLE DATENSÄTZE LADEN UND KOMBINIEREN
all_data <- map(dataset_ids, ~load_and_process_data(.x, data_path)) |>
  rbindlist()

# 6. ARTIKEL REKONSTRUIEREN, DUPLIKATE ENTFERNEN UND METRIKEN BERECHNEN
unique_sentences_per_article <- unique(all_data, by = c("url", "sentence_text"))

reconstructed_texts <- unique_sentences_per_article[, .(
  full_text = paste(sentence_text, collapse = " "),
  sentence_count = .N
), by = .(url, date)][, word_count := str_count(full_text, "\\S+")] |> # HIER WIRD DIE WORTANZAHL ERGÄNZT
  na.omit(cols = "url")

# 7. ERGEBNISSE ANZEIGEN UND SPEICHERN
print(head(reconstructed_texts))

fwrite(reconstructed_texts, "reconstructed_articles_with_counts_dynamic.csv")
