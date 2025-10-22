 # Corpus partitioning and keyness/collocation analysis
prepare_corpus_subsets <- function(toks_all, toks_subset) {
  # Create a dfm from the full corpus
  dfm_all <- dfm(toks_all)
  
  # Get document names for the subset
  subset_docnames <- docnames(toks_subset)
  
  # Create the target dfm
  target_dfm <- dfm_subset(dfm_all, docnames(dfm_all) %in% subset_docnames)
  
  # Create the reference tokens (documents not in the subset)
  reference_toks <- tokens_subset(toks_all, !(docnames(toks_all) %in% subset_docnames))
  reference_dfm <- dfm(reference_toks)
  
  return(list(target = target_dfm, reference = reference_dfm))
}


# Calculates keyness between a target and reference corpus
run_keyness <- function(target_dfm, reference_dfm, target_name, reference_name) {
  
  cat(paste0("\n--- Keyness Analysis: [", target_name, "] vs. [", reference_name, "] ---\n"))
  
  # Assign document variables for grouping
  docvars(target_dfm, "corpus_group") <- "target"
  docvars(reference_dfm, "corpus_group") <- "reference"
  
  dfm_combined <- rbind(target_dfm, reference_dfm)
  
  # Calculate keyness, adding a frequency ratio with add-one smoothing
  keyness_result <- textstat_keyness(dfm_combined, target = dfm_combined$corpus_group == "target") %>%
    mutate(freq_ratio = (n_target + 1) / (n_reference + 1)) %>%
    arrange(desc(freq_ratio))
  
  print(head(keyness_result, 20))
  
  return(keyness_result)
}

# Identifie significant collocations within specified tokens object
run_collocation_analysis <- function(toks_scandal, toks_disaster) {
  
  cat("\n--- Collocation Analysis ---\n")
  
  # Calculate and arrange collocations for the scandal corpus
  colloc_scandal <- textstat_collocations(
    toks_scandal, size = 2, min_count = 10, scoring = "lambda"
  ) %>% 
    arrange(-lambda)
  
  # Calculate and arrange collocations for the disaster corpus
  colloc_disaster <- textstat_collocations(
    toks_disaster, size = 2, min_count = 10, scoring = "lambda"
  ) %>% 
    arrange(-lambda)
  
  cat("Top 10 Scandal Collocations:\n")
  print(head(colloc_scandal, 10))
  
  cat("\nTop 10 Disaster Collocations:\n")
  print(head(colloc_disaster, 10))
  
  return(list(scandal = colloc_scandal, disaster = colloc_disaster))
}

# Update the crisis dictionary with new keywords, ensuring no duplicates
update_crisis_dictionary <- function(crisis_df_filtered, new_keywords_to_add) {
  
  cat("\n--- Updating Crisis Dictionary ---\n")
  
  # Lemmatize new keywords to ensure consistency
  lemmatized_keywords <- map_chr(new_keywords_to_add$Keyword, function(kw) {
    lem_toks <- tokens(kw, what = "word") |> 
      tokens_tolower() |> 
      tokens_replace(
        pattern = lexicon::hash_lemmas$token,
        replacement = lexicon::hash_lemmas$lemma
      )
    return(paste(as.character(lem_toks), collapse = " "))
  })
  
  new_keywords_df <- new_keywords_to_add |> 
    mutate(Keyword_Lemma = lemmatized_keywords) |> 
    distinct(Keyword_Lemma, .keep_all = TRUE)
  
  # Combine old and new keywords, ensuring no duplicates
  crisis_df_final <- bind_rows(crisis_df_filtered, new_keywords_df) |> 
    distinct(Keyword_Lemma, .keep_all = TRUE) |> 
    arrange(Main_Category, Primary_Theme, Keyword_Lemma)
  
  # Convert the final data frame to a quanteda dictionary
  crisis_list_final <- crisis_df_final |> 
    split(f = crisis_df_final$Main_Category) |> 
    map(~ .x |>  split(f = crisis_df_final$Primary_Theme) |> 
          map(~ .$Keyword_Lemma))
  
  crisis_dict_final <- dictionary(crisis_list_final)
  
  cat("Dictionary update complete.\n")
  
  return(list(dataframe = crisis_df_final, dictionary = crisis_dict_final))
}