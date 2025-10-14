# Perform validation and identify errors
perform_binary_validation <- function(tokens_object, gold_standard_df, dictionary_object) {
  
  cat("--- Running binary validation... ---\n")
  toks_validation <- tokens_subset(tokens_object, docnames(tokens_object) %in% gold_standard_df$doc_id)
  
  dict_results_df <- tokens_lookup(toks_validation, dictionary = dictionary_object) |>
    dfm() |>
    quanteda::convert(to = "data.frame") |>
    (\(x) {
      mutate(x, dict_hit = rowSums(select(x, -doc_id)) > 0)
    })() |>
    select(doc_id, dict_hit)
  
  validation_df <- gold_standard_df |>
    mutate(is_relevant = ifelse(manual_class == "Crisis", 1, 0)) |>
    left_join(dict_results_df, by = "doc_id") |>
    mutate(dict_hit = ifelse(is.na(dict_hit), FALSE, dict_hit))
  
  evaluation <- validation_df |>
    summarise(
      tp = sum(dict_hit == TRUE & is_relevant == 1),
      fp = sum(dict_hit == TRUE & is_relevant == 0),
      fn = sum(dict_hit == FALSE & is_relevant == 1),
      tn = sum(dict_hit == FALSE & is_relevant == 0)
    ) |>
    mutate(
      precision = tp / (tp + fp),
      recall = tp / (tp + fn),
      f1_score = 2 * (precision * recall) / (precision + recall),
      n_sample = tp + fp + fn + tn
    )
  
  return(list(summary = evaluation, details = validation_df))
}

# Analyze keywords in false positives
analyze_false_positives <- function(fp_tokens, dictionary_object) {
  all_keywords <- unlist(dictionary_object) |> unique()
  
  dfm_fp <- dfm(fp_tokens) |> 
    dfm_select(pattern = all_keywords, selection = "keep") 
  
  keyword_freq <- textstat_frequency(dfm_fp)
  
  fp_keywords <- enframe(keyword_frequencies, name = "keyword", value = "false_positive_count") |>
    filter(false_positive_count > 1) |>
    arrange(desc(false_positive_count))
  
  return(fp_keywords)
}

# Extract the context around keywords in false positives

extract_fp_kwic <- function(fp_tokens, dictionary_object) {
  
  all_fp_triggers <- kwic(fp_tokens, pattern = dictionary_object)
  
  fp_tbl <- as_tibble(all_fp_triggers) |>
    select(doc_id, from, to, pre, keyword, post) |>
    arrange(doc_id) 
  
  return(fp_tbl)
}

  
  
  