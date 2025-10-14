process_and_reconstruct_data <- function(data_path) {
  
  # Internal helper function to process one dataset chunk by its ID
  load_and_process_dataset <- function(id, path) {
    
    # Dynamically create file paths for this specific dataset
    paths <- list(
      sentences = file.path(path, paste0(id, "-sentences.txt")),
      sources   = file.path(path, paste0(id, "-sources.txt")),
      links     = file.path(path, paste0(id, "-inv_so.txt"))
    )
    
    # Load data using data.table::fread for performance
    sentences_dt <- data.table::fread(paths$sentences, col.names = c("sentence_id", "sentence_text"), sep = "\t", quote = "")
    sources_dt   <- data.table::fread(paths$sources,   col.names = c("source_id", "url", "date"),      sep = "\t", quote = "")
    links_dt     <- data.table::fread(paths$links,     col.names = c("source_id", "sentence_id"),   sep = "\t", quote = "")
    
    # Prefix IDs with the unique dataset_id to prevent collisions
    sentences_dt[, sentence_id := paste(id, sentence_id, sep = "_")]
    sources_dt[,   source_id   := paste(id, source_id,   sep = "_")]
    links_dt[,     sentence_id := paste(id, sentence_id, sep = "_")]
    links_dt[,     source_id   := paste(id, source_id,   sep = "_")]
    
    # Efficiently merge data tables using keys
    data.table::setkey(sentences_dt, sentence_id)
    data.table::setkey(links_dt, sentence_id)
    merged_dt <- sentences_dt[links_dt]
    
    data.table::setkey(sources_dt, source_id)
    data.table::setkey(merged_dt, source_id)
    full_dt <- sources_dt[merged_dt]
    
    return(full_dt)
  }
  

  # Identify all sentence files to determine the dataset IDs
  sentence_files <- list.files(path = data_path, pattern = "-sentences\\.txt$", full.names = TRUE)
  if (length(sentence_files) == 0) {
    stop("No sentence files found. Check the `data_path` directory.")
  }
  dataset_ids <- stringr::str_remove(basename(sentence_files), "-sentences\\.txt$")
  
  # Map the processing function over each ID and combine results
  all_data <- purrr::map(dataset_ids, ~load_and_process_dataset(.x, data_path)) |>
    data.table::rbindlist()
  
  # Reconstruct articles, remove duplicate sentences, and calculate metrics
  unique_sentences_per_article <- unique(all_data, by = c("url", "sentence_text"))
  
  reconstructed_texts <- unique_sentences_per_article[, .(
    full_text = paste(sentence_text, collapse = " "),
    sentence_count = .N
  ), by = .(url, date)][, word_count := stringr::str_count(full_text, "\\S+")] |>
    na.omit(cols = "url")
  
  return(reconstructed_texts)
}
