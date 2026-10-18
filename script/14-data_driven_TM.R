run_reseeded_lda <- function(tokens_object, classification_df, seed = 1102025) {
  
  cat("\n=== STARTING STAGE 2: RESEEDED TOPIC MODELING (7 TOPICS) ===\n")
  
  # CONSTRUCT EMPIRICAL SEED DICTIONARY
  
  reseeded_list <- list(
    # LEGAL: The mechanism of resolution (Discovered in Stage 1)
    Legal_Proceedings = c("court", "lawsuit", "sue", "judge", "settlement", 
                          "allegation", "claim", "file", "lawyer", "legal",
                          "class_action", "litigation", "fine", "penalty"),
    
    # LABOR RELATIONS: Internal workforce disputes (Discovered in Stage 1)
    # Focused on unions and contracts, distinct from 'Human Rights'
    Labor_Relations = c("union", "strike", "worker", "wage", "employee", 
                        "labor", "staff", "job", "pay", "unionize",
                        "negotiation", "walkout"),
    
    # SOCIAL & INSTITUTIONAL: External pressure & Moral legitimacy (Restored)
    # Merges Political (Lobbying) + Ethical (Human Rights, Boycotts)
    Social_Institutional = c("boycott", "lobbying", "human_rights", "child_labor", 
                             "ngo", "campaign", "protest", "activist", "ethics", 
                             "reform", "animal_welfare", "deregulation", "politics"),
    
    # SUSTAINABILITY: The 'Green' frame (Promoted from Residuals)
    Sustainability = c("sustainability", "plastic", "recycle", "carbon", "emission", 
                       "reduce", "waste", "green", "environment", "climate",
                       "net_zero", "footprint", "biodiversity"),
    
    # GEOPOLITICS: Macro-environmental shocks (Promoted from Residuals)
    Geopolitics = c("russia", "war", "ukraine", "sanction", "conflict", 
                    "global", "supply_chain", "disruption", "trade", "border"),
    
    # ORGANIZATIONAL DEVIANCE: The core 'Scandal' act
    # Cleaned of legal terms to focus on the 'Event' (Poisoning/Fraud)
    Organizational_Deviance = c("recall", "contamination", "salmonella", "safety", 
                                "bribe", "fraud", "corruption", "misconduct", "scandal",
                                "poison", "tainted", "negligence", "listeria"),
    
    # OPERATIONAL CRISIS: Non-deviant business failures
    Operational_Crisis = c("shortage", "halt", "closure", "inflation", 
                           "cost", "price", "delay", "loss", "profit_warning",
                           "bankruptcy", "debt")
  )
  
  seed_dictionary <- dictionary(reseeded_list)
  
  cat("Seed Topology Defined (7 Topics):\n")
  print(seed_dictionary)
  
  # SUBSET CORPUS (CRISIS DOCS ONLY)
  crisis_doc_ids <- classification_df |> 
    filter(dict_class == "Crisis") |> 
    pull(doc_id)
  
  # Join multi-word seeds written with "_" (e.g. "supply chain" -> "supply_chain")
  multiword_seeds <- grep("_", unlist(reseeded_list, use.names = FALSE), value = TRUE)
  
  toks_crisis <- tokens_subset(tokens_object, docnames(tokens_object) %in% crisis_doc_ids) |>
    tokens_compound(pattern = phrase(gsub("_", " ", multiword_seeds)))
  
  # DFM CLEANING
  industry_stopwords <- c(
    "food", "product", "products", "company", "companies", 
    "market", "industry", "consumer", "consumers", "customer",
    "report", "reported", "said", "say", "stated", "according",
    "year", "years", "time", "group", "business",
    "cent", "billion", "million", "quarter", "share", "inc", "corp"
  )
  
  dfm_tm <- dfm(toks_crisis) |>
    dfm_remove(stopwords("en")) |>
    dfm_remove(industry_stopwords) |>
    dfm_trim(min_docfreq = 0.01, max_docfreq = 0.25, docfreq_type = "prop") 
  
  cat(paste0("DFM Dimensions: ", nfeat(dfm_tm), " features.\n"))

  # Report seed words that are missing from the DFM (e.g. removed by trimming)
  missing_seeds <- setdiff(gsub(" ", "_", unlist(seed_dictionary, use.names = FALSE)), featnames(dfm_tm))
  if (length(missing_seeds) > 0) {
    message("Seed words not in the DFM (ignored by the model): ",
            paste(sort(missing_seeds), collapse = ", "))
  }
  
  # RUN MODEL
  
  cat("Running textmodel_seededlda (Max Iter = 2000)...\n")
  
  set.seed(seed)
  slda_model <- textmodel_seededlda(
    dfm_tm,
    dictionary = seed_dictionary,
    residual = 5, 
    max_iter = 2000,
    verbose = TRUE
  )
  
  # RESULTS
  cat("\nTop Terms per Reseeded Topic:\n")
  print(terms(slda_model, n = 15))
  
  # Dominant Topic Assignment
  doc_topics <- topics(slda_model)
  
  # Topic Probabilities (Theta) - Critical for mixed-frame analysis
  doc_probs <- slda_model$theta |>
    as.data.frame() |>
    rownames_to_column("doc_id") |>
    as_tibble()
  
  assignments_df <- tibble(
    doc_id = names(doc_topics),
    final_topic = as.character(doc_topics)
  )
  
  return(list(
    model = slda_model,
    doc_assignments = assignments_df,
    topic_probabilities = doc_probs
  ))
}