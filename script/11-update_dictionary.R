# Update dictionary
refine_final_dictionary <- function(current_dict_df, terms_to_add_df, terms_to_remove_vec) {
  
  cat("--- Starting final dictionary refinement... ---\n")
  
  # Remove ambiguous terms
  unique_terms_to_remove <- unique(terms_to_remove_vec)
  
  refined_df <- current_dict_df |>
    filter(!Keyword_Lemma %in% unique_terms_to_remove)
  
  cat(paste("Removed", nrow(current_dict_df) - nrow(refined_df), "ambiguous terms.\n"))
  
  # Add new precise terms
  final_df <- refined_df |>
    bind_rows(terms_to_add_df) |>
    distinct(Keyword_Lemma, .keep_all = TRUE) |>
    arrange(Main_Category, Primary_Theme, Keyword_Lemma)
  
  cat(paste("Added", nrow(terms_to_add_df), "new precise terms.\n"))
  
  # Rebuild the dictionary structure
  final_list <- final_df |>
    split(f = final_df[['Main_Category']]) |> 
    
    map(~ .x |> 
        split(f = .x[['Primary_Theme']]) |> 
        map(~ .x[['Keyword_Lemma']]))
  
  final_dictionary <- dictionary(final_list)
  
  cat("--- Final dictionary successfully rebuilt. ---\n")
  
  return(list(dataframe = final_df, dictionary = final_dictionary))
}
