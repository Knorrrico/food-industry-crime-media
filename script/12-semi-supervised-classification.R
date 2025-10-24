# Run naive Bayes classification and compare with dictionary approach
run_naive_bayes_comparison <- function(corpus_tokens, gold_data,
                                       target_levels = c("Crisis", "Reference"),
                                       dfm_trim_min_prop = 0.01,
                                       dfm_trim_max_prop = 0.90,
                                       output_filename = "gold_comparison_nb_dict.csv") {
  
  # Check required libraries
  if (!requireNamespace("quanteda", quietly = TRUE)) stop("Package 'quanteda' needed.")
  if (!requireNamespace("quanteda.textmodels", quietly = TRUE)) stop("Package 'quanteda.textmodels' needed.")
  if (!requireNamespace("dplyr", quietly = TRUE)) stop("Package 'dplyr' needed.")
  
  cat("\n=== NAIVE BAYES CLASSIFICATION PIPELINE START ===\n")
  
  #  Prepare DFM for full corpus
  cat("\n--- Creating full DFM ---\n")
  dfm_all <- dfm(corpus_tokens)
  
  #  Prepare training subset from gold_dat-
  cat("\n--- Creating gold-standard training subset from gold_data ---\n")
  # Ensure only documents present in the gold_data are selected
  dfm_train <- dfm_subset(
    dfm_all,
    docnames(dfm_all) %in% gold_data$doc_id
  )
  
  # Ensure the labels vector matches the order of the documents in dfm_train
  gold_data_ordered <- gold_data |>
    filter(doc_id %in% docnames(dfm_train)) |>
    arrange(match(doc_id, docnames(dfm_train)))
  
  if (nrow(gold_data_ordered) != ndoc(dfm_train)) {
    stop("Document count mismatch between DFM subset and gold data.")
  }
  
  labels_train <- gold_data_ordered$manual_class
  
  #  Prune features (stabilize model)
  cat(paste0("\n--- Trimming features (", dfm_trim_min_prop * 100, "% < df < ", dfm_trim_max_prop * 100, "%) ---\n"))
  dfm_train_pruned <- dfm_trim(
    dfm_train,
    min_docfreq = dfm_trim_min_prop,
    max_docfreq = dfm_trim_max_prop,
    docfreq_type = "prop"
  )
  cat("Remaining features:", nfeat(dfm_train_pruned), "\n")
  
  # Train Naive Bayes model
  cat("\n--- Training Naive Bayes model ---\n")
  # Ensure labels are factors before training
  labels_train_factor <- factor(labels_train, levels = target_levels)
  naive_bayes_model <- textmodel_nb(dfm_train_pruned, labels_train_factor, smooth = 1)
  
  #  Predict on gold-standard subset
  cat("\n--- Predicting on gold-standard subset ---\n")
  predictions_gold <- predict(naive_bayes_model, dfm_train_pruned)
  
  #  Evaluate performance
  cat("\n--- Evaluating performance ---\n")
  # Re-factor to ensure correct order for confusion matrix calculation
  predictions_corrected <- factor(predictions_gold, levels = target_levels)
  
  conf_matrix_nb <- table(Actual = labels_train_factor, Predicted = predictions_corrected)
  cat("\nConfusion Matrix (Naive Bayes):\n")
  print(conf_matrix_nb)
  
  positive_class <- target_levels[1]
  negative_class <- target_levels[2]
  
  # Calculate metrics for the positive class
  tp <- conf_matrix_nb[positive_class, positive_class]
  fp <- conf_matrix_nb[negative_class, positive_class]
  fn <- conf_matrix_nb[positive_class, negative_class]
  
  precision <- tp / (tp + fp)
  recall <- tp / (tp + fn)
  f1 <- 2 * (precision * recall) / (precision + recall)
  
  performance_metrics <- data.frame(
    Metric = c("Precision", "Recall", "F1-Score"),
    Value = c(precision, recall, f1)
  )
  
  cat(paste0("\nPerformance Metrics for '", positive_class, "':\n"))
  cat("Precision:", round(precision, 3), "\n")
  cat("Recall:", round(recall, 3), "\n")
  cat("F1-Score:", round(f1, 3), "\n")
  
  # --- 7️⃣ Combine manual, Naive Bayes, and dictionary results ---
  cat("\n--- Creating comparison table ---\n")
  
  gold_comparison <- gold_data_ordered |>
    mutate(
      nb_predicted = predictions_gold,
      # Assuming dict_hit is boolean (TRUE/FALSE) or binary (1/0)
      dict_predicted = ifelse(dict_hit == TRUE | dict_hit == 1, positive_class, negative_class)
    ) |>
    select(doc_id, manual_class, nb_predicted, dict_hit, dict_predicted)
  
  cat("\nPreview of gold sample comparison (15 rows):\n")
  print(head(gold_comparison, 15))
  
  #  show agreement rates
  agreement_summary <- gold_comparison |>
    dplyr::mutate(
      nb_agreement = nb_predicted == manual_class,
      dict_agreement = dict_predicted == manual_class
    ) |>
    dplyr::summarise(
      nb_agree_rate = mean(nb_agreement, na.rm = TRUE),
      dict_agree_rate = mean(dict_agreement, na.rm = TRUE)
    )
  
  cat("\nAgreement Summary (Accuracy):\n")
  print(agreement_summary)
  
  return(list(
    conf_matrix_nb = conf_matrix_nb,
    performance_metrics = performance_metrics,
    agreement_summary = agreement_summary,
    gold_comparison = gold_comparison
  ))
}