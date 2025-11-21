run_seeded_lda <- function(dfm_target,
                           seed_dictionary,
                           n_residual_topics = 5,
                           trim_min_df = 5,
                           trim_max_df_prop = 0.70,
                           alpha = 0.1,
                           beta = 0.1) {
  
  if (!requireNamespace("quanteda", quietly = TRUE)) stop("Package 'quanteda' needed.")
  if (!requireNamespace("seededlda", quietly = TRUE)) stop("Package 'seededlda' needed.")
  
  cat("--- Starting Seeded LDA Model ---\n")
  cat("Original DFM dimensions:", ndoc(dfm_target), "docs,", nfeat(dfm_target), "features.\n")
  
  min_freq_type <- if (trim_min_df < 1) "prop" else "count"
  

  dfm_trimmed_min <- dfm_trim(
    dfm_target,
    min_docfreq = trim_min_df,
    docfreq_type = min_freq_type
  )
  
  cat("DFM dimensions after min_docfreq trim:", ndoc(dfm_trimmed_min), "docs,", nfeat(dfm_trimmed_min), "features.\n")
  

  dfm_trimmed <- dfm_trim(
    dfm_trimmed_min, 
    max_docfreq = trim_max_df_prop,
    docfreq_type = "prop" 
  )
  
  cat("Trimmed DFM dimensions (final):", ndoc(dfm_trimmed), "docs,", nfeat(dfm_trimmed), "features.\n")
  
  if (nfeat(dfm_trimmed) == 0) {
    stop("DFM trimming resulted in 0 features. Check trim parameters.")
  }
  

  cat(paste0("Running model with ", length(seed_dictionary), " seed topics and ",
             n_residual_topics, " residual topics...\n"))
  
  model <- textmodel_seededlda(
    dfm_trimmed,
    dictionary = seed_dictionary,
    residual = n_residual_topics,
    alpha = alpha,
    beta = beta,
    verbose = TRUE
  )
  
  cat("--- Seeded LDA Model complete. ---\n")
  return(model)
}