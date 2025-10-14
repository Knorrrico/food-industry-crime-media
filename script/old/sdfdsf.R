library(tidyverse)
library(quanteda)
library(lubridate)

data_articles <- read_csv("data/food_industry_articles.csv")
crisis_df <- read_csv("data/crisis_keywords_init.csv")

crisis_list <- crisis_df |>
  split(f = crisis_df$Main_Category) |>
  map(~ .x |> split(f = .x$Primary_Theme) |> map(~ .$Keyword))

crisis_dict <- dictionary(crisis_list)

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

corpus_full <- corpus(data_articles, docid_field = "doc_id", text_field = "body")

toks_full <- tokens(corpus_full, remove_punct = TRUE, remove_symbols = TRUE) |>
  tokens_tolower()

dfm_keywords <- dfm(toks_full) |>
  dfm_select(pattern = crisis_dict, valuetype = "glob")

keyword_hits <- dfm_keywords |>
  quanteda::convert(to = "data.frame") |>
  # Pivot von Wide zu Long Format
  pivot_longer(-doc_id, names_to = "keyword", values_to = "count") |>
  # Nur Treffer behalten
  filter(count > 0)

keyword_doc_freq <- keyword_hits |>
  group_by(keyword) |>
  summarise(document_frequency = n()) |>
  arrange(desc(document_frequency))

print(keyword_doc_freq, n = 15)

target_docnames <- docnames(dfm_keywords[rowSums(dfm_keywords) > 0, ])

corpus_target <- corpus_full[docnames(corpus_full) %in% target_docnames]
corpus_reference <- corpus_full[!docnames(corpus_full) %in% target_docnames]

print(paste("Gesamtzahl der Artikel:", ndoc(corpus_full)))
print(paste("Dokumente im Target Corpus:", ndoc(corpus_target)))
print(paste("Dokumente im Reference Corpus:", ndoc(corpus_reference)))

keywords_to_remove <- c(
  "ban*", "pressure", "campaign*", 
  "inflation", "war", "waste", "logistic*", "fire", "influenc*",
  "violence", "conflict*", "donat*", "sanction*"
)

crisis_df <- crisis_df |>
  filter(!Keyword %in% keywords_to_remove)

crisis_list <- crisis_df |>
  split(f = crisis_df$Main_Category) |>
  map(~ .x |> split(f = .x$Primary_Theme) |> map(~ .$Keyword))

crisis_dict <- dictionary(crisis_list)

dfm_scandal <- dfm(toks_full) |>
  dfm_select(pattern = crisis_dict["Scandal"], valuetype = "glob")
scandal_docnames <- docnames(dfm_scandal[rowSums(dfm_scandal) > 0, ])

scandal_docnames <- dfm(toks_full) |>
  dfm_select(pattern = crisis_dict["Scandal"], valuetype = "glob") |>
  dfm_subset(rowSums(dfm(.)) > 0) |>
  docnames()

disaster_docnames <- dfm(toks_full) |>
  dfm_select(pattern = crisis_dict["Disaster"], valuetype = "glob") |>
  dfm_subset(rowSums(dfm(.)) > 0) |>
  docnames()


corpus_scandal <- corpus_full[docnames(corpus_full) %in% scandal_docnames]
data_scandal <- data_articles |> filter(doc_id %in% scandal_docnames)

corpus_not_scandal <- corpus_full[!docnames(corpus_full) %in% scandal_docnames]
data_not_scandal <- data_articles |> filter(!doc_id %in% scandal_docnames)


corpus_disaster <- corpus_full[docnames(corpus_full) %in% disaster_docnames]
data_disaster <- data_articles |> filter(doc_id %in% disaster_docnames)

corpus_not_disaster <- corpus_full[!docnames(corpus_full) %in% disaster_docnames]
data_not_disaster <- data_articles |> filter(!doc_id %in% disaster_docnames)


exclusive_scandal_docs <- setdiff(scandal_docnames, disaster_docnames)
exclusive_disaster_docs <- setdiff(disaster_docnames, scandal_docnames)

corpus_scandal_exclusive <- corpus_full[docnames(corpus_full) %in% exclusive_scandal_docs]
corpus_disaster_exclusive <- corpus_full[docnames(corpus_full) %in% exclusive_disaster_docs]


print("--- Analysepaar 1: Scandal vs. Not Scandal ---")
print(paste("Scandal Docs:", ndoc(corpus_scandal)))
print(paste("Not Scandal Docs:", ndoc(corpus_not_scandal)))

print("--- Analysepaar 3: Exclusive Scandal vs. Exclusive Disaster ---")
print(paste("Exclusive Scandal Docs:", ndoc(corpus_scandal_exclusive)))
print(paste("Exclusive Disaster Docs:", ndoc(corpus_disaster_exclusive)))

