#  Pandoc conversion function with debug 
convert_directory_with_pandoc_debug <- function(input_dir, output_dir) {
  executable_path <- Sys.which("pandoc")
  if (executable_path == "") {
    stop("path to pandoc executable not found.")
  }
  cat("path:", executable_path, "'.\n", sep = "")
  
  if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)
  
  rtf_files <- list.files(input_dir, pattern = "\\.rtf$", full.names = TRUE, ignore.case = TRUE)
  if (length(rtf_files) == 0) stop("no RTF file found: ", input_dir)
  
  cat("convert ", length(rtf_files), " files\n")
  
  success_count <- 0
  failure_count <- 0
  
  for (rtf_file in rtf_files) {
    cat("------------------------------------------------------------------\n")
    cat("latest file:", basename(rtf_file), "\n")
    
    txt_file <- file.path(output_dir, paste0(tools::file_path_sans_ext(basename(rtf_file)), ".txt"))
    
    args <- c("-f", "rtf", "-t", "plain", "-o", shQuote(txt_file), shQuote(rtf_file))
    
    command_string <- paste(c(shQuote(executable_path), args), collapse = " ")
    cat("execute:", command_string, "\n")
    
    exit_code <- system2("pandoc", args = args, stdout = TRUE, stderr = TRUE)
    
    status_attr <- attr(exit_code, "status")
    
    if (is.null(status_attr) || status_attr == 0) {
      cat("success\n")
      success_count <- success_count + 1
    } else {
      cat("error!\n")
      cat("Pandoc exit-code:", status_attr, "\n")
      cat("error message:\n", paste(exit_code, collapse = "\n"), "\n")
      failure_count <- failure_count + 1
    }
  }
  
  cat("==================================================================\n")
  cat("done.\n")
  cat("successful:", success_count, "| failed:", failure_count, "\n")
  cat("==================================================================\n")
}