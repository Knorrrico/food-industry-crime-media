# Perform validation and identify errors
perform_binary_validation <- function(tokens_object, gold_standard_df, dictionary_object, N_min = 1) {
  
  cat("--- Running binary validation with minimum hits =", N_min, "---\n")
  
  # Subset tokens to only include gold standard documents
  toks_validation <- tokens_subset(tokens_object, docnames(tokens_object) %in% gold_standard_df$doc_id)
  
  # Apply dictionary lookup, convert to DFM, then to data.frame
  dict_results_df <- tokens_lookup(toks_validation, dictionary = dictionary_object) |>
    dfm() |>
    convert(to = "data.frame") |>
    (\(x) {mutate(x, dict_hit = rowSums(select(x, -doc_id)) >= N_min)})() |>
    select(doc_id, dict_hit)
  
  # Prepare gold standard data and join with dictionary results
  validation_df <- gold_standard_df |>
    mutate(is_relevant = ifelse(manual_class == "Crisis", 1, 0)) |>
    left_join(dict_results_df, by = "doc_id") |>
    # Handle cases where documents might be in gold standard but not in tokens_object
    mutate(dict_hit = ifelse(is.na(dict_hit), FALSE, dict_hit))
  
  # Calculate performance metrics
  evaluation <- validation_df |>
    summarise(
      tp = sum(dict_hit == TRUE & is_relevant == 1),
      fp = sum(dict_hit == TRUE & is_relevant == 0),
      fn = sum(dict_hit == FALSE & is_relevant == 1),
      tn = sum(dict_hit == FALSE & is_relevant == 0)
    ) |>
    mutate(
      precision = if_else(tp + fp > 0, tp / (tp + fp), 0),
      recall = if_else(tp + fn > 0, tp / (tp + fn), 0),
      f1_score = if_else(precision + recall > 0, 2 * (precision * recall) / (precision + recall), 0),
      n_sample = tp + fp + fn + tn
    )
  
  # Format output for presentation (matching the original request)
  metrics_output <- tribble(
    ~Metric, ~Score,
    "Precision", evaluation$precision,
    "Recall", evaluation$recall,
    "F1-Score", evaluation$f1_score
  )
  
  cat("--- Confusion Matrix (N_min =", N_min, ") ---\n")
  confusion_matrix <- tribble(
    ~Manual, ~`Dictionary: Crisis`, ~`Dictionary: Reference`,
    "Crisis", evaluation$tp, evaluation$fn,
    "Reference", evaluation$fp, evaluation$tn
  )
  print(confusion_matrix)
  
  cat("\n--- Performance Metrics for 'Crisis' class (N_min =", N_min, ") ---\n")
  print(metrics_output)
  
  return(list(summary = evaluation, details = validation_df))
}

analyze_false_positives <- function(fp_tokens, dictionary_object) {
  # Compound multi-word keywords first, otherwise they never appear as features
  dfm_fp <- fp_tokens |>
    tokens_compound(pattern = dictionary_object) |>
    dfm() |> 
    dfm_select(pattern = dictionary_object, selection = "keep") 
  
  keyword_freq <- textstat_frequency(dfm_fp)
  

  fp_keywords <- keyword_freq |>
    select(keyword = feature, false_positive_count = frequency) |>
    filter(false_positive_count > 1) |>
    arrange(desc(false_positive_count))
  
  return(fp_keywords)
}

# Extract the context around keywords in false positives

extract_fp_kwic <- function(fp_tokens, dictionary_object) {
  
  all_fp_triggers <- kwic(fp_tokens, pattern = dictionary_object)
  
  fp_tbl <- as_tibble(all_fp_triggers) |>
    select(docname, from, to, pre, keyword, post) |>
    arrange(docname)
  
  return(fp_tbl)
}
