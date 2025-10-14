# Define function to patch RTF files
patch_rtf_apostrophe_errors <- function(input_dir, output_dir) {
  
  # Ensure the output directory exists, create it if it doesn't
  if (!dir.exists(output_dir)) {
    cat("Output directory not found. Creating:", output_dir, "\n")
    dir.create(output_dir, recursive = TRUE)
  }
  
  rtf_files <- list.files(
    input_dir, 
    pattern = "\\.rtf$", 
    full.names = TRUE, 
    ignore.case = TRUE
  )
  
  if (length(rtf_files) == 0) {
    warning("No RTF files found in the input directory.")
    return(invisible(NULL))
  }
  
  # Defect pattern and replacement
  pattern_to_fix <- "(\\\\'[a-fA-F0-9]{2})'"
  replacement_string <- "\\1\\\\'27" # Correct UTF-8 apostrophe code
  
  files_patched <- 0
  
  for (input_file in rtf_files) {
    file_content <- readChar(input_file, file.info(input_file)$size)
    
    if (str_detect(file_content, pattern_to_fix)) {
      patched_content <- str_replace_all(
        file_content, 
        pattern_to_fix, 
        replacement_string
      )
      
      output_file <- file.path(output_dir, basename(input_file))
      
      writeLines(patched_content, output_file, useBytes = TRUE)
      
      cat("-> Patched:", basename(input_file), "\n")
      files_patched <- files_patched + 1
    }
  }
  
  cat("------------------------------------------------------------------\n")
  cat("Progress:", files_patched, "of", length(rtf_files), "files modified and saved to", output_dir, "\n")
}
