perform_interactive_coding <- function(corpus,
                                       sample_doc_ids,
                                       scandal_themes_list,
                                       disaster_themes_list,
                                       save_path = NULL) {
  # Initialize an empty list to store results
  coding_results <- list()
  total_docs <- length(sample_doc_ids)
  cat(paste0("Starting interactive coding for ", total_docs, " articles...\n"))
  cat("Press '0' or 'Esc' at any prompt to terminate the process.\n")
  
  # Loop through each document ID in the sample
  for (i in 1:total_docs) {
    current_doc_id <- sample_doc_ids[i]
    doc <- corpus_subset(corpus, docnames(corpus) == current_doc_id)
    headline <- docvars(doc, "headline")
    text_body <- as.character(doc)
    
    # Display document information
    cat("\n\n------------------------------------------------------------\n")
    cat(paste0("--- Document ", i, " of ", total_docs, " (ID: ", current_doc_id, ") ---\n\n"))
    cat("HEADLINE: ", headline, "\n\n")
    cat("BODY (first 5000 characters):\n", str_trunc(text_body, 5000), "\n\n")
    
    # Hierarchical coding prompts
    main_class <- NA_character_
    main_category <- NA_character_
    primary_theme <- NA_character_
    
    # Main Classification
    main_class_choice <- menu(
      choices = c("Crisis", "Reference (Non-Crisis)", "SKIP / Unsure"),
      title = "1. Is this article about a 'Crisis' or is it 'Reference'?"
    )
    
    # Process choice
    if (main_class_choice > 0) {
      main_class <- switch(main_class_choice, "Crisis", "Reference", "SKIP")
    } else {
      # User pressed 0 or cancelled
      cat("\nCoding process terminated by user.\n")
      break # Exit the for loop
    }
    
    # Crisis Main Category (if applicable)
    if (!is.na(main_class) && main_class == "Crisis") {
      main_cat_choice <- menu(
        choices = c("Scandal", "Disaster", "Miscellaneous"),
        title = "\n2. What type of Crisis is this?"
      )
      if (main_cat_choice > 0) {
        main_category <- switch(main_cat_choice, "Scandal", "Disaster", "Miscellaneous")
      } else {
        # User pressed 0 or cancelled
        cat("\nCoding process terminated by user.\n")
        break # Exit the for loop
      }
    }
    
    # Primary Theme (if applicable)
    if (!is.na(main_category)) {
      if (main_category == "Scandal") {
        theme_choice <- menu(choices = scandal_themes_list, title = "\n3. Which 'Scandal' Theme best fits?")
        if (theme_choice > 0) {
          primary_theme <- scandal_themes_list[theme_choice]
        } else {
          # User pressed 0 or cancelled
          cat("\nCoding process terminated by user.\n")
          break # Exit the for loop
        }
      } else if (main_category == "Disaster") {
        theme_choice <- menu(choices = disaster_themes_list, title = "\n3. Which 'Disaster' Theme best fits?")
        if (theme_choice > 0) {
          primary_theme <- disaster_themes_list[theme_choice]
        } else {
          # User pressed 0 or cancelled
          cat("\nCoding process terminated by user.\n")
          break # Exit the for loop
        }
      } else if (main_category == "Miscellaneous") {
        primary_theme <- "Miscellaneous"
      }
    }
    
    # Store result if the document was not skipped
    if (!is.na(main_class) && main_class != "SKIP") {
      coded_row <- tibble(
        doc_id = current_doc_id,
        manual_class = main_class,
        manual_main_category = main_category,
        manual_primary_theme = primary_theme
      )
      coding_results[[current_doc_id]] <- coded_row
      
      # Save progress after every article so a crash does not lose the session
      if (!is.null(save_path)) {
        write_csv(coded_row, save_path, append = file.exists(save_path))
      }
    }
  }
  
  # Combine list of tibbles into a single data frame
  gold_standard_df <- bind_rows(coding_results)
  cat("\n Coding complete.\n")
  
  return(gold_standard_df)
}