# Load packages 
library(tidyverse)
library(furrr)

# Input and output directories and files 
rtf_input_dir   <- "data/rtf"
txt_output_dir  <- "data/txt"
csv_output_file <- "data/food_industry_articles.csv"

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

extract_elements <- function(article_txt) {
  
  #extract metadata fields based on a pattern
  extract_meta_field <- function(lines, pattern) {
    line <- str_subset(lines, pattern)
    if (length(line) > 0) {
      #first match only, remove pattern and trim whitespace
      return(str_remove(line[1], pattern) %>% str_trim())
    } else {
      return(NA_character_)
    }
  }
  
  #preprocess the article text; split into lines, remove empty lines and image placeholders
  article_lines <- str_split_1(article_txt, "\\n")
  article_clean <- article_lines[article_lines != "" & article_lines != "[image]"] |> 
    trimws()
  
  # fail if there are not enough lines
  if (length(article_clean) < 3) {
    return(
      tibble(
        headline = NA_character_, body = NA_character_, source = NA_character_,
        date = NA_character_, length = NA_character_, company = NA_character_,
        industry = NA_character_, geographic = NA_character_
      )
    )
  }
  
  #mandatory fields: headline, source, date
  headline <- article_clean[1]
  source   <- article_clean[2]
  date     <- article_clean[3]
  length   <- extract_meta_field(article_clean, "^Length:")
  
  #find the body text boundaries
  body_start_index <- which(tolower(article_clean) == "body")
  #if "Body" is not found, assume it starts after the date line
  if (length(body_start_index) == 0) {
    body_start_index <- 3 
  }
  
  #end of body is marked by "Classification" or "Load-Date:"
  class_index     <- which(article_clean == "Classification")
  load_date_index <- grep("^Load-Date:", article_clean)
  
  #find first occurrence of either marker
  end_markers <- c(class_index, load_date_index)
  
  if (length(end_markers) > 0) {
    body_end_index <- min(end_markers) - 1
  } else {
    #if no end marker is found, assume body goes to the end of the article
    body_end_index <- length(article_clean)
  }
  
  #extract body text
  if (body_end_index > body_start_index) {
    body_text <- article_clean[(body_start_index + 1):body_end_index] |> 
      paste(collapse = " ") |> 
      str_trim()
  } else {
    body_text <- "" #empty body if indices are not valid
  }
  
  #optional metadata fields
  #define classification block start
  meta_block <- if(length(class_index) > 0) article_clean[class_index:length(article_clean)] else ""
  
  company    <- extract_meta_field(meta_block, "^Company:")
  industry   <- extract_meta_field(meta_block, "^Industry:")
  geographic <- extract_meta_field(meta_block, "^Geographic:")
  subject    <- extract_meta_field(meta_block, "^Subject:")
  
  #tibble output
  return(
    tibble(
      headline = headline,
      body = body_text,
      source = source,
      date = date,
      length = length,
      company = company,
      industry = industry,
      geographic = geographic,
      subject = subject
    )
  )
}

#execution of the full process 
#convert RTF to TXT files with debug output
convert_directory_with_pandoc_debug(rtf_input_dir, txt_output_dir)

#read and parse the TXT files
txt_files <- list.files(txt_output_dir, pattern = "\\.txt$", full.names = TRUE)
if (length(txt_files) == 0) stop("no TXT file found: ", txt_output_dir)

plan(multisession)

articles_list <- furrr::future_map(txt_files, function(file_path) {
  full_text <- paste(readLines(file_path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  #split the full text into individual articles
  articles <- str_split_1(full_text, "Ende des Dokuments")
  #remove very short articles
  articles <- articles[str_length(trimws(articles)) > 5] 
  
  #repeat the extraction for all articles in the file and combine results
  parsed_data <- map(articles, extract_elements) |> 
    bind_rows() |> 
    #add source file and group information
    mutate(
      source_file = basename(file_path),
      source_group = basename(file_path) |> 
        str_remove("\\.txt$") |> 
        str_remove("\\d+$") |> 
        str_trim()
    )
  return(parsed_data)
}, .progress = TRUE)

plan(sequential)

#combine all parsed data into a single data frame
data_news <- bind_rows(articles_list) |> 
  filter(!is.na(headline)) |> 

  select(
    source_group, source_file, date, source, headline, body, length,
    company, industry, geographic, subject
  )

#write data to CSV file
#write.csv(data_news, file = csv_output_file, row.names = FALSE, fileEncoding = "UTF-8")

cat("finished:\n")
print(head(data_news, 5))
