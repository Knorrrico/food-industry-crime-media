run_theme_seeded_lda <- function(tokens_object, classification_df, keywords_df, seed = 1102025) {
  
  cat("\n=== STARTING THEME-BASED SEEDED LDA ===\n")
  
  # PREPARE THE SEED DICTIONARY 

  
  cat("Refining Seed Taxonomy...\n")
  
  seeds_refined <- keywords_df |>
    mutate(
      Seed_Topic = case_when(
        # MERGE 1: Political + Ethical -> "Social_Institutional"
        Primary_Theme %in% c("Political", "Ethical") ~ "Social_Institutional",
        
        # MERGE 2: Biological + Natural -> "Ecological_Shock"
        Primary_Theme %in% c("Biological", "Natural") ~ "Ecological_Shock",
        
        # RENAME: Corporate Misconduct -> "Organizational_Deviance"
        Primary_Theme == "Corporate Misconduct" ~ "Organizational_Deviance",
        
        # KEEP OTHERS AS IS
        TRUE ~ Primary_Theme
      )
    ) |>
    # Remove duplicates that might occur after merging
    distinct(Seed_Topic, Keyword_Lemma)
  
  # Print the new balance of seeds
  print(table(seeds_refined$Seed_Topic))
  
  # Create the dictionary object
  seed_list <- split(seeds_refined$Keyword_Lemma, seeds_refined$Seed_Topic)
  seed_dictionary <- dictionary(seed_list)
  
  # SUBSET CORPUS (CRISIS DOCS ONLY)
  # Filter for documents classified as 'Crisis' by your Dictionary logic
  crisis_doc_ids <- classification_df |> 
    filter(dict_class == "Crisis") |> 
    pull(doc_id)
  
  cat(paste0("\nModeling ", length(crisis_doc_ids), " documents identified as Crisis.\n"))
  
  toks_crisis <- tokens_subset(tokens_object, docnames(tokens_object) %in% crisis_doc_ids) |>
    # Join multi-word seeds ("class action" -> "class_action") so they can be matched
    tokens_compound(pattern = seed_dictionary)
  
  # DFM CREATION & CLEANING
  industry_stopwords <- c(
    "food", "product", "products", "company", "companies", 
    "market", "industry", "consumer", "consumers", "customer",
    "report", "reported", "said", "say", "stated", "according",
    "year", "years", "time", "group", "business", "global",
    "price", "prices", "sales"
  )
  
  dfm_tm <- dfm(toks_crisis) |>
    dfm_remove(stopwords("en")) |>
    dfm_remove(industry_stopwords) |>
    # Trim extremes to focus on specific frames
    dfm_trim(min_docfreq = 0.01, max_docfreq = 0.25, docfreq_type = "prop") 
  
  if(nfeat(dfm_tm) == 0) stop("DFM empty after trimming. Relax trim parameters.")

  # Report seed words that are missing from the DFM (e.g. removed by trimming)
  missing_seeds <- setdiff(gsub(" ", "_", unlist(seed_dictionary, use.names = FALSE)), featnames(dfm_tm))
  if (length(missing_seeds) > 0) {
    message("Seed words not in the DFM (ignored by the model): ",
            paste(sort(missing_seeds), collapse = ", "))
  }
  
  # RUN SEEDED LDA
  
  cat("Running seeded LDA with refined themes...\n")
  set.seed(seed)
  slda_model <- textmodel_seededlda(
    dfm_tm,
    dictionary = seed_dictionary,
    residual = 5, 
    max_iter = 2000,
    verbose = TRUE
  )
  
  # EXTRACT & SAVE
  cat("\nTop Terms per Theme:\n")
  print(terms(slda_model, n = 15))
  
  # Assign dominant topic
  doc_topics <- topics(slda_model)
  results_df <- tibble(doc_id = names(doc_topics), lda_topic = as.character(doc_topics))
  
  return(list(
    model = slda_model,
    doc_assignments = results_df,
    seed_stats = table(seeds_refined$Seed_Topic)
  ))
}