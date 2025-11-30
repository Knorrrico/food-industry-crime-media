run_robust_naive_bayes <- function(corpus_tokens, gold_data, n_folds = 5) {
  
  cat("\n=== ROBUST NAIVE BAYES (Multinomial, ", n_folds, "-Fold CV) ===\n")
  
  # 1. Prepare Data aligned with Gold Standard
  toks_gold <- tokens_subset(corpus_tokens, docnames(corpus_tokens) %in% gold_data$doc_id)
  
  # Match rows to gold_data labels
  gold_data_aligned <- gold_data |>
    filter(doc_id %in% docnames(toks_gold)) |>
    arrange(match(doc_id, docnames(toks_gold)))
  
  # Define Labels
  y_labels <- factor(gold_data_aligned$manual_class, levels = c("Crisis", "Reference"))
  
  # 2. Setup Cross-Validation
  set.seed(1102025)
  folds <- createFolds(y_labels, k = n_folds, list = TRUE, returnTrain = TRUE)
  
  cv_results <- data.frame(Fold = integer(), Precision = double(), Recall = double(), F1 = double())
  
  # 3. The CV Loop
  for(i in seq_along(folds)) {
    train_idx <- folds[[i]]
    test_idx  <- setdiff(seq_along(y_labels), train_idx)
    
    # Create Train/Test Tokens first (to avoid data leakage during trimming)
    toks_train <- toks_gold[train_idx]
    toks_test  <- toks_gold[test_idx]
    y_train    <- y_labels[train_idx]
    y_test     <- y_labels[test_idx]
    
    # Create DFM and Trim based ONLY on Training Data (Simulate real world)
    # Using your original parameters: min_docfreq = 1%
    dfm_train <- dfm(toks_train) |>
      dfm_trim(min_docfreq = 0.01, max_docfreq = 0.90, docfreq_type = "prop") 
    
    # Match Test DFM features to Train DFM
    dfm_test <- dfm(toks_test) |>
      dfm_match(features = featnames(dfm_train))
    
    # Train NB (Multinomial - Default)
    # This matches your original script's logic
    nb_model <- textmodel_nb(dfm_train, y_train, smooth = 1) 
    
    # Predict
    preds <- predict(nb_model, newdata = dfm_test)
    
    # Metrics
    cm <- table(Actual = y_test, Predicted = preds)
    
    # Safe metric calculation
    tp <- if("Crisis" %in% rownames(cm) & "Crisis" %in% colnames(cm)) cm["Crisis", "Crisis"] else 0
    fp <- if("Reference" %in% rownames(cm) & "Crisis" %in% colnames(cm)) cm["Reference", "Crisis"] else 0
    fn <- if("Crisis" %in% rownames(cm) & "Reference" %in% colnames(cm)) cm["Crisis", "Reference"] else 0
    
    prec <- ifelse((tp + fp) > 0, tp / (tp + fp), 0)
    rec  <- ifelse((tp + fn) > 0, tp / (tp + fn), 0)
    f1   <- ifelse((prec + rec) > 0, 2 * (prec * rec) / (prec + rec), 0)
    
    cv_results <- rbind(cv_results, data.frame(Fold = i, Precision = prec, Recall = rec, F1 = f1))
  }
  
  # 4. Final Output
  avg_metrics <- colMeans(cv_results[,-1])
  cat("\nAverage Cross-Validation Performance (Multinomial):\n")
  print(avg_metrics)
  
  return(cv_results)
}