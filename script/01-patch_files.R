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
    output_file <- file.path(output_dir, basename(input_file))

    if (str_detect(file_content, pattern_to_fix)) {
      file_content <- str_replace_all(
        file_content,
        pattern_to_fix,
        replacement_string
      )
      cat("-> Patched:", basename(input_file), "\n")
      files_patched <- files_patched + 1
    }

    # Write every file, patched or not, so that no article is lost downstream
    writeLines(file_content, output_file, useBytes = TRUE)
  }

  cat("------------------------------------------------------------------\n")
  cat("Progress:", files_patched, "of", length(rtf_files), "files patched;",
      length(rtf_files), "files written to", output_dir, "\n")
}
