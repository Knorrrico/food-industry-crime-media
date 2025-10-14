# Update dictionary
refine_final_dictionary <- function(current_dict_df, terms_to_add_df, terms_to_remove_vec) {
  
  cat("--- Starting final dictionary refinement... ---\n")
  
  # Step 1: Remove ambiguous keywords
  # We use `Keyword_Lemma` for removal to catch all variations.
  # Ensure the removal list is unique.
  unique_terms_to_remove <- unique(terms_to_remove_vec)
  
  refined_df <- current_dict_df |>
    dplyr::filter(!Keyword_Lemma %in% unique_terms_to_remove)
  
  cat(paste("Removed", nrow(current_dict_df) - nrow(refined_df), "ambiguous terms.\n"))
  
  # Step 2: Add new, more precise keywords
  # The `improved_terms_df` is expected to have a `Keyword_Lemma` column.
  # If not, it should be added before calling this function.
  final_df <- refined_df |>
    dplyr::bind_rows(terms_to_add_df) |>
    dplyr::distinct(Keyword_Lemma, .keep_all = TRUE) |>
    dplyr::arrange(Main_Category, Primary_Theme, Keyword_Lemma)
  
  cat(paste("Added", nrow(terms_to_add_df), "new precise terms.\n"))
  
  # Step 3: Rebuild the quanteda dictionary object from the final data frame
  final_list <- final_df |>
    split(f = .$Main_Category) |>
    purrr::map(~ .x |> split(f = .$Primary_Theme) |> purrr::map(~ .$Keyword_Lemma))
  
  final_dictionary <- quanteda::dictionary(final_list)
  
  cat("--- Final dictionary successfully rebuilt. ---\n")
  
  return(list(dataframe = final_df, dictionary = final_dictionary))
}