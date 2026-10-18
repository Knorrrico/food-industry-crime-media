# Cleans an articles data frame by creating doc_ids and handling dates
clean_articles_data <- function(articles_df) {
  articles_df |>
    distinct(headline, body, .keep_all = TRUE) |>
    filter(!is.na(body) & body != "") |>
    mutate(temp_id = row_number()) |>
    mutate(date = suppressWarnings(as_date(parse_date_time(date, orders = c(
      "ymd HMS", "mdy", "mdy HMS", "ymd", "dmy"))))) |>
    mutate(doc_id = if_else(
      is.na(date),
      str_c("ART_NODATE_", temp_id),
      # Note: "%Ym%d" (not "%Y%m%d") is kept on purpose, because the hand-coded
      # gold standard refers to documents by these IDs
      str_c("ART_", format(date, "%Ym%d"), "_", temp_id)
    )) |>
    select(-temp_id)
}

# Preprocesses a corpus object into lemmatized tokens
preprocess_tokens <- function(corpus_obj, custom_stops = NULL) {
  toks <- tokens(
    corpus_obj, remove_punct = TRUE, remove_symbols = TRUE,
    remove_numbers = TRUE, remove_url = TRUE
  ) |>
    tokens_tolower() |>
    tokens_remove(pattern = stopwords("en"))
  
  if (!is.null(custom_stops)) {
    toks <- tokens_remove(toks, pattern = custom_stops)
  }
  
  # Lemmatize using the lexicon hash_lemmas table
  tokens_replace(
    toks,
    pattern = lexicon::hash_lemmas$token,
    replacement = lexicon::hash_lemmas$lemma
  )
}

process_main_corpus <- function(articles_df, custom_stopwords = NULL) {
  
  articles_cleaned <- clean_articles_data(articles_df)
  main_corpus <- corpus(articles_cleaned, text_field = "body", docid_field = "doc_id")
  main_tokens <- preprocess_tokens(main_corpus, custom_stops = custom_stopwords)
  
  return(list(
    cleaned_df = articles_cleaned,
    corpus = main_corpus,
    tokens = main_tokens
  ))
}

# Creates a lemmatized quanteda dictionary from a keywords data frame
create_lemmatized_dictionary <- function(keywords_df) {
  lemmatized_keywords <- map_chr(keywords_df$Keyword, ~{
    lem_toks <- tokens(.x, what = "word") |>
      tokens_tolower() |>
      tokens_replace(
        pattern = lexicon::hash_lemmas$token,
        replacement = lexicon::hash_lemmas$lemma
      )
    paste(as.character(lem_toks), collapse = " ")
  })
  
  crisis_df_lemma <- keywords_df |>
    mutate(Keyword_Lemma = lemmatized_keywords) |>
    distinct(Keyword_Lemma, .keep_all = TRUE)
  
  # Create the dictionary object first
  final_dictionary <- dictionary(split(
    crisis_df_lemma$Keyword_Lemma,
    crisis_df_lemma$Primary_Theme
  ))
  
  # Return a named list containing both objects
  return(list(
    dictionary = final_dictionary,
    dataframe = crisis_df_lemma
  ))
}

# Processes and samples a reference corpus from LC
process_reference_corpus <- function(ref_texts_df, sample_size = 1000000) {
  
  ref_corpus <- corpus(ref_texts_df, text_field = "full_text")
  ref_corpus <- corpus_sample(ref_corpus, size = min(sample_size, ndoc(ref_corpus)))
  
  ref_tokens <- preprocess_tokens(ref_corpus)
  
  return(ref_tokens)
}

