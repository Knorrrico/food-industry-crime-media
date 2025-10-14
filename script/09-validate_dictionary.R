# Classify documents using a dictionary based on highest scoring match
classify_documents_with_dictionary <- function(tokens_object, dictionary_object) {
  
  cat("--- Applying dictionary to classify documents... ---\n")
  toks_lookup <- tokens_lookup(tokens_object, dictionary = dictionary_object, nested_scope = "dictionary")
  dfm_lookup <- dfm(toks_lookup)
  
  if (quanteda::nfeat(dfm_lookup) == 0) {
    cat("Warning: Dictionary found no matches in the corpus.\n")
    return(
      tibble(
        doc_id = docnames(tokens_object),
        dict_class = "Reference",
        dict_main_category = NA_character_,
        dict_primary_theme = NA_character_,
        dict_keyword_type = NA_character_
      )
    )
  }
  
  lookup_df <- quanteda::convert(dfm_lookup, to = "data.frame") |>
    tibble::as_tibble() |>
    dplyr::rename(doc_id = doc_id) |>
    tidyr::pivot_longer(!doc_id, names_to = "key", values_to = "count") |>
    dplyr::filter(count > 0)
  
  classification_df <- lookup_df |>
    dplyr::group_by(doc_id) |>
    dplyr::arrange(desc(count)) |>
    dplyr::slice(1) |>
    dplyr::ungroup() |>
    tidyr::separate(
      key,
      into = c("dict_main_category", "dict_primary_theme", "dict_keyword_type"),
      sep = "\\.",
      fill = "right",
      remove = FALSE
    ) |>
    dplyr::mutate(dict_class = "Crisis") |>
    dplyr::select(doc_id, dict_class, dict_main_category, dict_primary_theme, dict_keyword_type)
  
  all_docs <- tibble::tibble(doc_id = docnames(tokens_object))
  full_classification <- all_docs |>
    dplyr::left_join(classification_df, by = "doc_id") |>
    dplyr::mutate(dict_class = ifelse(is.na(dict_class), "Reference", dict_class))
  
  cat("--- Classification complete. ---\n")
  return(full_classification)
}

# Evaluate dictionary performance
evaluate_dictionary_performance <- function(classified_df, gold_standard_df) {
  
  cat("--- Evaluating dictionary performance against gold standard... ---\n")
  comparison_df <- gold_standard_df |>
    dplyr::inner_join(classified_df, by = "doc_id")
  
  conf_matrix <- table(
    `Manual` = comparison_df$manual_class,
    `Dictionary` = comparison_df$dict_class
  )
  
  print(conf_matrix)
  
  if("Crisis" %in% rownames(conf_matrix) && "Crisis" %in% colnames(conf_matrix)){
    TP <- conf_matrix["Crisis", "Crisis"]
    FP <- if("Reference" %in% rownames(conf_matrix)) conf_matrix["Reference", "Crisis"] else 0
    FN <- if("Reference" %in% colnames(conf_matrix)) conf_matrix["Crisis", "Reference"] else 0
  } else {
    TP <- 0; FP <- 0; FN <- 0
  }
  
  precision <- if ((TP + FP) > 0) TP / (TP + FP) else 0
  recall <- if ((TP + FN) > 0) TP / (TP + FN) else 0
  f1_score <- if ((precision + recall) > 0) 2 * (precision * recall) / (precision + recall) else 0
  
  metrics <- tibble::tibble(
    Metric = c("Precision", "Recall", "F1-Score"),
    Score = c(precision, recall, f1_score)
  )
  
  cat("\nPerformance Metrics for 'Crisis' class:\n")
  print(metrics)
  
  return(list(confusion_matrix = conf_matrix, metrics = metrics))
}