# Analyzes initial keyword hits in a tokenized corpus 
analyze_keyword_hits <- function(tokens_object, dictionary_object) {
  
  # Compound tokens based on multi-word dictionary entries
  toks_compounded <- tokens_compound(tokens_object, pattern = dictionary_object)
  dfm_from_compounded <- dfm(toks_compounded)
  
  # Isolate DFM features that are in the dictionary
  dfm_keywords <- dfm_select(dfm_from_compounded, pattern = dictionary_object)
  
  # Calculate document frequency for each keyword
  keyword_hits <- dfm_keywords |>
    convert(to = "data.frame") |>
    pivot_longer(-doc_id, names_to = "keyword", values_to = "count") |>
    filter(count > 0)
  
  keyword_doc_freq <- keyword_hits |>
    group_by(keyword) |>
    summarise(document_frequency = n()) |>
    arrange(desc(document_frequency))
  
  # Identify crisis vs. non-crisis documents and subset the tokens
  target_docnames <- docnames(dfm_keywords[rowSums(dfm_keywords) > 0, ])
  is_target <- docnames(tokens_object) %in% target_docnames
  
  toks_crisis <- tokens_subset(tokens_object, subset = is_target)
  toks_non_crisis <- tokens_subset(tokens_object, subset = !is_target)
  
  # Create a summary data frame
  token_summary <- data.frame(
    Category = c("Crisis", "Non-Crisis", "Total"),
    Documents = c(ndoc(toks_crisis), ndoc(toks_non_crisis), ndoc(tokens_object)),
    Total_Tokens = c(sum(ntoken(toks_crisis)), sum(ntoken(toks_non_crisis)), sum(ntoken(tokens_object))),
    Unique_Types = c(length(types(toks_crisis)), length(types(toks_non_crisis)), length(types(tokens_object)))
  )
  
  # Return all results in a named list
  return(list(
    keyword_frequencies = keyword_doc_freq,
    corpus_summary = token_summary,
    crisis_tokens = toks_crisis,
    non_crisis_tokens = toks_non_crisis
  ))
}

# Refines a dictionary by removing specified keywords and subsets tokens accordingly
refine_dictionary_and_subset <- function(lemmatized_keywords_df, tokens_object, keywords_to_remove) {
  
  # Filter the keyword data frame to remove unwanted terms
  crisis_df_filtered <- lemmatized_keywords_df |>
    filter(!Keyword %in% keywords_to_remove, !Keyword_Lemma %in% keywords_to_remove)
  
  # Rebuild the dictionary from the lemmatized keywords, because the tokens are lemmatized too
  # (requires 'Main_Category', 'Primary_Theme' and 'Keyword_Lemma' columns)
  crisis_list_filtered <- crisis_df_filtered |>
    split(f = crisis_df_filtered$Main_Category) |>
    map(~ .x |> split(f = .x$Primary_Theme) |> map(~ .$Keyword_Lemma))
  crisis_dict_filtered <- dictionary(crisis_list_filtered)
  
  # Identify document sets for each major theme
  # Multi-word entries ("class action") only match after compounding the tokens
  dfm_food <- tokens_object |>
    tokens_compound(pattern = crisis_dict_filtered) |>
    dfm()
  
  scandal_docnames <- dfm_select(dfm_food, pattern = crisis_dict_filtered["Scandal"]) |>
    (\(x) x[rowSums(x) > 0, ])() |>
    docnames()
  
  disaster_docnames <- dfm_select(dfm_food, pattern = crisis_dict_filtered["Disaster"]) |>
    (\(x) x[rowSums(x) > 0, ])() |>
    docnames()
  
  dfm_keywords_filtered <- dfm_select(dfm_food, pattern = crisis_dict_filtered)
  crisis_docnames <- docnames(dfm_keywords_filtered[rowSums(dfm_keywords_filtered) > 0, ])
  
  # Subset the tokens based on the refined dictionary and themes
  toks_crisis_refined <- tokens_subset(tokens_object, docnames(tokens_object) %in% crisis_docnames)
  toks_scandal <- tokens_subset(tokens_object, docnames(tokens_object) %in% scandal_docnames)
  toks_disaster <- tokens_subset(tokens_object, docnames(tokens_object) %in% disaster_docnames)
  
  # Return the new dictionary and the final token sets
  return(list(
    refined_dictionary = crisis_dict_filtered,
    crisis_tokens = toks_crisis_refined,
    scandal_tokens = toks_scandal,
    disaster_tokens = toks_disaster,
    filtered_dataframe = crisis_df_filtered
  ))
}