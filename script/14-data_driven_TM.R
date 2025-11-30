# 14-refine_topic_model.R - Empirical Model Refinement (Corrected) ====
# Dependencies: seededlda, quanteda, tidyverse

library(seededlda)
library(quanteda)
library(tidyverse)

run_reseeded_lda <- function(tokens_object, classification_df) {
  
  cat("\n=== STARTING STAGE 2: RESEEDED TOPIC MODELING (7 TOPICS) ===\n")
  
  # 1. CONSTRUCT EMPIRICAL SEED DICTIONARY
  # This topology balances "Internal/Operational" issues with "External/Social" pressures.
  
  reseeded_list <- list(
    # 1. LEGAL: The mechanism of resolution (Discovered in Stage 1)
    Legal_Proceedings = c("court", "lawsuit", "sue", "judge", "settlement", 
                          "allegation", "claim", "file", "lawyer", "legal",
                          "class_action", "litigation", "fine", "penalty"),
    
    # 2. LABOR RELATIONS: Internal workforce disputes (Discovered in Stage 1)
    # Focused on unions and contracts, distinct from 'Human Rights'
    Labor_Relations = c("union", "strike", "worker", "wage", "employee", 
                        "labor", "staff", "job", "pay", "unionize",
                        "negotiation", "walkout"),
    
    # 3. SOCIAL & INSTITUTIONAL: External pressure & Moral legitimacy (Restored)
    # Merges Political (Lobbying) + Ethical (Human Rights, Boycotts)
    Social_Institutional = c("boycott", "lobbying", "human_rights", "child_labor", 
                             "ngo", "campaign", "protest", "activist", "ethics", 
                             "reform", "animal_welfare", "deregulation", "politics"),
    
    # 4. SUSTAINABILITY: The 'Green' frame (Promoted from Residuals)
    Sustainability = c("sustainability", "plastic", "recycle", "carbon", "emission", 
                       "reduce", "waste", "green", "environment", "climate",
                       "net_zero", "footprint", "biodiversity"),
    
    # 5. GEOPOLITICS: Macro-environmental shocks (Promoted from Residuals)
    Geopolitics = c("russia", "war", "ukraine", "sanction", "conflict", 
                    "global", "supply_chain", "disruption", "trade", "border"),
    
    # 6. ORGANIZATIONAL DEVIANCE: The core 'Scandal' act
    # Cleaned of legal terms to focus on the 'Event' (Poisoning/Fraud)
    Organizational_Deviance = c("recall", "contamination", "salmonella", "safety", 
                                "bribe", "fraud", "corruption", "misconduct", "scandal",
                                "poison", "tainted", "negligence", "listeria"),
    
    # 7. OPERATIONAL CRISIS: Non-deviant business failures
    Operational_Crisis = c("shortage", "halt", "closure", "inflation", 
                           "cost", "price", "delay", "loss", "profit_warning",
                           "bankruptcy", "debt")
  )
  
  seed_dictionary <- dictionary(reseeded_list)
  
  cat("Seed Topology Defined (7 Topics):\n")
  print(seed_dictionary)
  
  # 2. SUBSET CORPUS (CRISIS DOCS ONLY)
  crisis_doc_ids <- classification_df |> 
    filter(dict_class == "Crisis") |> 
    pull(doc_id)
  
  toks_crisis <- tokens_subset(tokens_object, docnames(tokens_object) %in% crisis_doc_ids)
  
  # 3. DFM CLEANING
  # Strict cleaning is vital here to prevent 'Business' terms from blurring these lines
  industry_stopwords <- c(
    "food", "product", "products", "company", "companies", 
    "market", "industry", "consumer", "consumers", "customer",
    "report", "reported", "said", "say", "stated", "according",
    "year", "years", "time", "group", "business", "global",
    "cent", "billion", "million", "quarter", "share", "inc", "corp"
  )
  
  dfm_tm <- dfm(toks_crisis) |>
    dfm_remove(stopwords("en")) |>
    dfm_remove(industry_stopwords) |>
    # Trim extremes
    dfm_trim(min_docfreq = 0.01, max_docfreq = 0.25, docfreq_type = "prop") 
  
  cat(paste0("DFM Dimensions: ", nfeat(dfm_tm), " features.\n"))
  
  # 4. RUN MODEL
  # We keep 5 residuals. If we have 7 strong seeds, the residuals should now be
  # truly random noise or very niche events (e.g. specific brand names).
  
  cat("Running textmodel_seededlda (Max Iter = 2000)...\n")
  
  slda_model <- textmodel_seededlda(
    dfm_tm,
    dictionary = seed_dictionary,
    residual = 5, 
    max_iter = 2000,
    verbose = TRUE
  )
  
  # 5. FORMAT RESULTS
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