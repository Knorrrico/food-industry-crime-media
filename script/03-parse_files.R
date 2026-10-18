# Load packages 
library(tidyverse)

# Parse text files to extract structured data
extract_elements <- function(article_txt) {
  
  # Extract metadata fields based on a pattern
  extract_meta_field <- function(lines, pattern) {
    line <- str_subset(lines, pattern)
    if (length(line) > 0) {
      # First match only, remove pattern and trim whitespace
      return(str_remove(line[1], pattern) |> str_trim())
    } else {
      return(NA_character_)
    }
  }
  
  # Preprocess the article text; split into lines, remove empty lines and image placeholders
  article_lines <- str_split_1(article_txt, "\\n")
  article_clean <- article_lines[article_lines != "" & article_lines != "[image]"] |> 
    trimws()
  
  # Fail if there are not enough lines
  if (length(article_clean) < 3) {
    return(
      tibble(
        headline = NA_character_, body = NA_character_, source = NA_character_,
        date = NA_character_, length = NA_character_, company = NA_character_,
        industry = NA_character_, geographic = NA_character_, subject = NA_character_
      )
    )
  }
  
  # Mandatory fields: headline, source, date
  headline <- article_clean[1]
  source   <- article_clean[2]
  date     <- article_clean[3]
  length   <- extract_meta_field(article_clean, "^Length:")
  
  # Find the body text boundaries
  # Use the first "Body" line only; an article may contain the word on its own line again
  body_start_index <- which(tolower(article_clean) == "body")[1]
  # If "Body" is not found, assume it starts after the date line
  if (is.na(body_start_index)) {
    body_start_index <- 3 
  }
  
  # End of body is marked by "Classification" or "Load-Date:"
  class_index     <- which(article_clean == "Classification")[1]
  class_index     <- class_index[!is.na(class_index)]
  load_date_index <- grep("^Load-Date:", article_clean)
  
  # Find first occurrence of either marker
  end_markers <- c(class_index, load_date_index)
  
  if (length(end_markers) > 0) {
    body_end_index <- min(end_markers) - 1
  } else {
    # If no end marker is found, assume body goes to the end of the article
    body_end_index <- length(article_clean)
  }
  
  # Extract body text
  if (body_end_index > body_start_index) {
    body_text <- article_clean[(body_start_index + 1):body_end_index] |> 
      paste(collapse = " ") |> 
      str_trim()
  } else {
    body_text <- "" # Empty body if indices are not valid
  }
  
  # Optional metadata fields
  # Define classification block start
  meta_block <- if(length(class_index) > 0) article_clean[class_index:length(article_clean)] else ""
  
  company    <- extract_meta_field(meta_block, "^Company:")
  industry   <- extract_meta_field(meta_block, "^Industry:")
  geographic <- extract_meta_field(meta_block, "^Geographic:")
  subject    <- extract_meta_field(meta_block, "^Subject:")
  
  # tibble output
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