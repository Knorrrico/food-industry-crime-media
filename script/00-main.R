# Install packages if not already installed ====
# install.packages(c("tidyverse", "furrr", "stringr", "data.table", "quanteda", 
#                    "quanteda.textstats", "quanteda.textplots", "lubridate", 
#                    "lexicon", "tibble", "yardstick", "seededlda", "caret"))

# Load required packages ====
library(tidyverse)
library(furrr)
library(data.table)
library(quanteda)
library(quanteda.textstats)
library(quanteda.textplots)
library(quanteda.textmodels)
library(lexicon)
library(tibble)
library(yardstick)
library(seededlda)
library(caret)
library(jtools)
library(broom)
library(ggstance)
library(igraph)



# # External dependency ====
# # (For reproducibility. commented out by default, data files are included in the repo)
# # Script calls pandoc. Make sure it is installed and available in your system PATH.
# 
# # Check for a system dependency
# check_system_dependency <- function(executable_name) {
#   path <- Sys.which(executable_name)
#   
#   if (path == "") {
#     stop(
#       "Dependency not found: '", executable_name, "'.\n",
#       "This script cannot run without this software.\n",
#       "Please install '", executable_name, "' and ensure it is available in the system's PATH.\n",
#     )
#   }
#   
#   message("System dependency '", executable_name, "' found: ", path)
#   return(invisible(path))
# }
# 
# #check when the script starts
# tryCatch({
#   PANDOC_PATH <- check_system_dependency("pandoc")
# }, error = function(e) {
#   stop(e$message, call. = FALSE)
# })

# Set seed for reproducibility ====
set.seed(1102025)

# Pipeline switches ====
# The raw news exports and the interactive coding are not part of this repository.
# By default the pipeline starts from the cached intermediate files in data/.
RUN_PARSING <- FALSE   # TRUE: rebuild the article and reference corpora from raw files (steps 01-04)
RUN_CODING  <- FALSE   # TRUE: hand-code a new gold standard sample (step 08)

# Input and output files ====
rtf_raw_input_dir    <- "data/raw/rtf"
rtf_clean_output_dir <- "data/rtf"
txt_output_dir       <- "data/txt"
input_path_lc_data   <- "data/raw/LC_reference/"
articles_csv         <- "data/food_industry_articles.csv"
reference_csv        <- "data/reconstructed_LC_articles.csv"
keywords_csv         <- "data/crisis_keywords_init.csv"
gold_standard_csv    <- "data/gold_standard_coded.csv"

dir.create("output", showWarnings = FALSE)

# Steps 01-04: build the corpora from raw files ====
if (RUN_PARSING) {

  # 01-patch_files.R - Patch RTF files to fix apostrophe encoding issues
  source("script/01-patch_files.R")
  patch_rtf_apostrophe_errors(input_dir = rtf_raw_input_dir,
                              output_dir = rtf_clean_output_dir)

  # 02-convert_files.R - Convert RTF files to plain text
  source("script/02-convert_files.R")
  convert_directory_with_pandoc_debug(rtf_clean_output_dir, txt_output_dir)

  # 03-parse_files.R - Parse text files to extract structured data
  source("script/03-parse_files.R")

  txt_files <- list.files(txt_output_dir, pattern = "\\.txt$", full.names = TRUE)
  if (length(txt_files) == 0) stop("no TXT file found: ", txt_output_dir)

  plan(multisession)

  articles_list <- future_map(txt_files, function(file_path) {
    full_text <- paste(readLines(file_path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    # Split the full text into individual articles
    articles <- str_split_1(full_text, "Ende des Dokuments")
    # Remove very short articles
    articles <- articles[str_length(trimws(articles)) > 5]

    # Repeat the extraction for all articles in the file and combine results
    map(articles, extract_elements) |>
      bind_rows() |>
      # Add source file and group information
      mutate(
        source_file = basename(file_path),
        source_group = basename(file_path) |>
          str_remove("\\.txt$") |>
          str_remove("\\d+$") |>
          str_trim()
      )
  }, .progress = TRUE)

  plan(sequential)

  data_news <- bind_rows(articles_list) |>
    filter(!is.na(headline)) |>
    select(
      source_group, source_file, date, source, headline, body, length,
      company, industry, geographic, subject
    )
  write_csv(data_news, articles_csv)

  # 04-combine_LC_files.R - Combine and clean reconstructed LC articles
  source("script/04-combine_LC_files.R")
  reconstructed_articles <- process_and_reconstruct_data(data_path = input_path_lc_data)
  fwrite(reconstructed_articles, file = reference_csv)
}

# Load corpora and keyword list ====
data_articles       <- read_csv(articles_csv)
crisis_df           <- read_csv(keywords_csv)
reconstructed_texts <- read.csv(reference_csv)

# 05-preprocess_files.R - Preprocess text data ====
source("script/05-preprocess_files.R")

# Create lemmatized crisis keywords dictionary
crisis_dictionary <- create_lemmatized_dictionary(keywords_df = crisis_df)

# Process main articles corpus and reference corpus
main_corpus_processed <- process_main_corpus(articles_df = data_articles)

reference_tokens <- process_reference_corpus(ref_texts_df = reconstructed_texts)

# 06-refine_dictionary.R - Refine the crisis keywords dictionary ====
source("script/06-refine_dictionary.R")

# Run the analysis function on your initial dictionary
initial_analysis <- analyze_keyword_hits(
  tokens_object = main_corpus_processed$tokens,
  dictionary_object = crisis_dictionary$dictionary
)

# Define keywords to remove based on initial analysis
keywords_to_remove <- c(
  "risk", "pressure", "campaign", "inflation", "investigation", "charge",
  "war", "recall", "fire", "ban", "waste"
)

# Run the refinement function
refined_results <- refine_dictionary_and_subset(
  lemmatized_keywords_df = crisis_dictionary$dataframe,
  tokens_object = main_corpus_processed$tokens,
  keywords_to_remove = keywords_to_remove
)

# 07-keyness_analysis.R - Perform keyness analysis ====
source("script/07-keyness_analysis.R")

# Prepare data partitions for keyness and collocation analysis
toks_all <- main_corpus_processed$tokens

crisis_corpora <- prepare_corpus_subsets(toks_all, refined_results$crisis_tokens)
scandal_corpora <- prepare_corpus_subsets(toks_all, refined_results$scandal_tokens)
disaster_corpora <- prepare_corpus_subsets(toks_all, refined_results$disaster_tokens)

dfm_scandal <- dfm(refined_results$scandal_tokens)
dfm_disaster <- dfm(refined_results$disaster_tokens)

# Run keyness analysis between scandal and disaster corpora
keyness_results <- list()
keyness_results$food_vs_ref <- run_keyness(dfm(toks_all), dfm(reference_tokens), "Food", "External Ref")
keyness_results$crisis_vs_non <- run_keyness(crisis_corpora$target, crisis_corpora$reference, "Crisis", "Non-Crisis")
keyness_results$scandal_vs_rest <- run_keyness(
  dfm_remove(scandal_corpora$target, pattern = refined_results$refined_dictionary),
  dfm_remove(scandal_corpora$reference, pattern = refined_results$refined_dictionary),
  "Scandal", "Rest of Food"
)
keyness_results$disaster_vs_rest <- run_keyness(
  dfm_remove(disaster_corpora$target, pattern = refined_results$refined_dictionary),
  dfm_remove(disaster_corpora$reference, pattern = refined_results$refined_dictionary),
  "Disaster", "Rest of Food"
)
keyness_results$scandal_vs_disaster <- run_keyness(
  dfm_remove(dfm_scandal, pattern = refined_results$refined_dictionary),
  dfm_remove(dfm_disaster, pattern = refined_results$refined_dictionary),
  "Scandal", "Disaster"
)

# Run collocation analysis within scandal and disaster corpora
collocation_results <- run_collocation_analysis(
  toks_scandal = refined_results$scandal_tokens,
  toks_disaster = refined_results$disaster_tokens
)

# Keywords to add based on keyness and collocation results ====
new_keywords_to_add <- tribble(
  ~Keyword, ~Main_Category, ~Primary_Theme, ~Keyword_Type,
  # Scandal Keywords
  "police", "Scandal", "Corporate Misconduct", "Actor/Entity",
  "court", "Scandal", "Corporate Misconduct", "Legal/Regulatory",
  "fsis", "Scandal", "Corporate Misconduct", "Actor/Entity",
  "fccpc", "Scandal", "Corporate Misconduct", "Actor/Entity",
  "fsa", "Scandal", "Corporate Misconduct", "Actor/Entity",
  "ftc", "Scandal", "Corporate Misconduct", "Actor/Entity",
  "monocytogenes", "Scandal", "Corporate Misconduct", "Substance/Contaminant",
  "listeriosis", "Scandal", "Corporate Misconduct", "Condition/State",
  "jailed", "Scandal", "Corporate Misconduct", "Legal/Regulatory",
  "justice", "Scandal", "Corporate Misconduct", "Legal/Regulatory",
  "infringement", "Scandal", "Ethical", "Event",
  "injunction", "Scandal", "Corporate Misconduct", "Legal/Regulatory",
  "harassment", "Scandal", "Ethical", "Event",
  "defendant", "Scandal", "Corporate Misconduct", "Legal/Regulatory",
  "usda", "Scandal", "Corporate Misconduct", "Actor/Entity",
  "allegation", "Scandal", "Corporate Misconduct", "Legal/Regulatory",
  "attorney", "Scandal", "Corporate Misconduct", "Actor/Entity",
  "fssai", "Scandal", "Corporate Misconduct", "Actor/Entity",
  "victim", "Scandal", "Ethical", "Actor/Entity",
  "cfia", "Scandal", "Corporate Misconduct", "Actor/Entity",
  "misconduct", "Scandal", "Ethical", "Event",
  "sued", "Scandal", "Corporate Misconduct", "Legal/Regulatory",
  "fined", "Scandal", "Corporate Misconduct", "Legal/Regulatory",
  "penalty", "Scandal", "Corporate Misconduct", "Legal/Regulatory",
  "arrested", "Scandal", "Corporate Misconduct", "Legal/Regulatory",
  "class action", "Scandal", "Corporate Misconduct", "Legal/Regulatory",
  "ethical", "Scandal", "Ethical", "Concept",
  "complaint", "Scandal", "Corporate Misconduct", "Legal/Regulatory",
  "law", "Scandal", "Corporate Misconduct", "Legal/Regulatory",
  "public health", "Scandal", "Corporate Misconduct", "Concept",
  "human rights", "Scandal", "Ethical", "Concept",
  # Disaster Keywords
  "supply chain", "Disaster", "Operational", "Concept",
  "production halt", "Disaster", "Operational", "Event",
  "malfunction", "Disaster", "Operational", "Event",
  "shortage", "Disaster", "Operational", "Condition/State",
)


# Update the crisis dictionary with new keywords
crisis_dictionary <- update_crisis_dictionary(
  refined_results$filtered_dataframe, 
  new_keywords_to_add
)

# 08-create_gold_standard.R - Create a gold standard dataset through interactive coding ====
source("script/08-create_gold_standard.R")

if (RUN_CODING) {
  # Sample 400 documents for manual coding
  toks_sample <- tokens_sample(main_corpus_processed$tokens, size = 400, replace = FALSE)
  sample_doc_ids <- docnames(toks_sample)

  # Extract unique themes for Scandal and Disaster
  scandal_themes_list <- crisis_dictionary$dataframe |>
    filter(Main_Category == "Scandal") |>
    pull(Primary_Theme) |>
    unique() |>
    sort()

  disaster_themes_list <- crisis_dictionary$dataframe |>
    filter(Main_Category == "Disaster") |>
    pull(Primary_Theme) |>
    unique() |>
    sort()

  # Run interactive coding; every coded article is appended to the CSV right away
  gold_standard_df <- perform_interactive_coding(
    corpus = main_corpus_processed$corpus,
    sample_doc_ids = sample_doc_ids,
    scandal_themes_list = scandal_themes_list,
    disaster_themes_list = disaster_themes_list,
    save_path = "data/gold_standard_new.csv"  # copy to gold_standard_csv once complete
  )
}

# 09-validate_dictionary.R - Validate the crisis keywords dictionary ====
source("script/09-validate_dictionary.R")
# and
# 10-identify_errors.R - Perform error analysis and make final adjustments ====
source("script/10-identify_errors.R")

gold_standard_df <- read_csv(gold_standard_csv)

# Classify documents using the final dictionary
dictionary_classification <- classify_documents_with_dictionary(
  tokens_object = main_corpus_processed$tokens,
  dictionary_object = crisis_dictionary$dictionary
)

# Evaluate dictionary performance against the gold standard
classification_results <- evaluate_dictionary_performance(
  classified_df = dictionary_classification,
  gold_standard_df = gold_standard_df
)

# Run error analysis to identify false positives
error_analysis_results <- perform_binary_validation(
  tokens_object = main_corpus_processed$tokens,
  gold_standard_df = gold_standard_df,
  dictionary_object = crisis_dictionary$dictionary
)

# Gather false positive documents
error_details <- error_analysis_results$details
fp_docs <- error_details |> filter(dict_hit == TRUE & is_relevant == 0) |> pull(doc_id)
tokens_fp <- tokens_subset(main_corpus_processed$tokens, docnames(main_corpus_processed$tokens) %in% fp_docs)

# Minimum 2 hits to classify as 'Crisis'
fp_docs <- error_details |>
  filter(manual_class == "Reference" & dict_hit == TRUE) |>
  pull(doc_id)

fp_dfm <- tokens_fp |>
  dfm() |>
  dfm_select(pattern = crisis_dictionary$dictionary, selection = "keep")

fp_keyword_freq <- colSums(fp_dfm) |>
  sort(decreasing = TRUE)  

results_n2 <- perform_binary_validation(main_corpus_processed$tokens, gold_standard_df, crisis_dictionary$dictionary, N_min = 2)

# Analyze keywords in false positives
fp_frequncy_tble <- analyze_false_positives(
  fp_tokens = tokens_fp,
  dictionary_object = crisis_dictionary$dictionary
)

# Extract context around keywords in false positives
fp_kwic_context <- extract_fp_kwic(
  fp_tokens = tokens_fp,
  dictionary_object = crisis_dictionary$dictionary
)

# Documents that were relevant but missed by the dictionary
fn_docs <- error_details |>
  filter(dict_hit == FALSE & is_relevant == 1) |>
  pull(doc_id)

fn_docs_df <- main_corpus_processed$cleaned_df |>
  filter(doc_id %in% fn_docs) |>
  select(doc_id, body)

# 11-update_dictionary.R - Dictionary update based on error analysis ====
source("script/11-update_dictionary.R")

# Low-precision terms identified in the false positive analysis

terms_to_remove <- c(
  "police", "charge", "charges", "supply chain", 
  "violence","drought", "law", "animal welfare",
  "antitrust", "influence","petition", "injury", 
  "landfill", "container", "settlement","sue", "victim", 
  "hygiene", "penalty", "explosion", "conflict", "fine",
  "public health", "court", "climate change", "carbon footprint",
  "accident", "attorney", "flooding", "shortage", 
  "justice", "lawsuit", "methane", "scandal",
  "pandemic", "emission", "logistic", 
  "contamination", "toxin", "leak", "spoilage",
  "fatality", "inspection", "compliance", "palm oil",
  "ethical", "greenpeace", "ngo", "peta"
)

# Improved and more precise keywords to add
improved_terms_df <- tribble(
  ~Keyword, ~Main_Category, ~Primary_Theme, ~Keyword_Type, ~Keyword_Lemma,
  "criminal charge", "Scandal", "Corporate Misconduct", "Legal/Regulatory", "criminal charge",
  "criminal court", "Scandal", "Corporate Misconduct", "Legal/Regulatory", "criminal court",
  "criminal investigation", "Scandal", "Corporate Misconduct", "Legal/Regulatory", "criminal investigation",
  "criminal law", "Scandal", "Corporate Misconduct", "Legal/Regulatory", "criminal law",
  "criminal lawsuit", "Scandal", "Corporate Misconduct", "Legal/Regulatory", "criminal lawsuit",
  "industrial waste", "Scandal", "Environmental", "Substance/Contaminant", "industrial waste",
  "environmental law", "Scandal", "Environmental", "Legal/Regulatory", "environmental law",
  "environmental regulation", "Scandal", "Environmental", "Legal/Regulatory", "environmental regulation",
  "Big Dry", "Disaster", "Natural", "Event", "Big Dry",
  "contaminated", "Scandal", "Corporate Misconduct", "Condition/State", "contaminate",
  "veto", "Scandal", "Corporate Misconduct", "Legal/Regulatory", "veto",
  "privileged information", "Scandal", "Corporate Misconduct", "Concept", "privileged information",
  "price gouging", "Scandal", "Corporate Misconduct", "Concept", "price gouging",
  "retrenched", "Scandal", "Corporate Misconduct", "Event", "retrench",
  "unlawful termination", "Scandal", "Corporate Misconduct", "Legal/Regulatory", "unlawful termination",
  "wage dumping", "Scandal", "Corporate Misconduct", "Concept", "wage dumping",
  "bacterial contamination", "Scandal", "Corporate Misconduct", "Condition/State", "bacterial contamination",
  "food contamination", "Scandal", "Corporate Misconduct", "Condition/State", "food contamination",
  "poor hygiene", "Scandal", "Corporate Misconduct", "Condition/State", "poor hygiene",
  "food hygiene", "Scandal", "Corporate Misconduct", "Concept", "food hygiene",
  "failed inspection", "Scandal", "Corporate Misconduct", "Event", "fail inspection",
  "safety inspection", "Scandal", "Corporate Misconduct", "Event", "safety inspection",
  "non-compliance", "Scandal", "Corporate Misconduct", "Legal/Regulatory", "non-compliance",
  "public health risk", "Scandal", "Corporate Misconduct", "Concept", "public health risk",
  "public health hazard", "Scandal", "Corporate Misconduct", "Concept", "public health hazard",
  "industrial accident", "Scandal", "Corporate Misconduct", "Event", "industrial accident",
  "workplace accident", "Scandal", "Corporate Misconduct", "Event", "workplace accident",
  "antitrust violation", "Scandal", "Corporate Misconduct", "Legal/Regulatory", "antitrust violation",
  "carbon emission", "Scandal", "Environmental", "Outcome", "carbon emission",
  "ghg emission", "Scandal", "Environmental", "Outcome", "ghg emission",
  "methane emission", "Scandal", "Environmental", "Outcome", "methane emission",
  "palm oil deforestation", "Scandal", "Environmental", "Event", "palm oil deforestation"
)

refined_crisis_dictionary <- refine_final_dictionary(
  current_dict_df = crisis_dictionary$dataframe,
  terms_to_add_df = improved_terms_df,
  terms_to_remove_vec = terms_to_remove
)

# Classify documents using the fully refined dictionary
dictionary_classification <- classify_documents_with_dictionary(
  tokens_object = main_corpus_processed$tokens,
  dictionary_object = refined_crisis_dictionary$dictionary
)

# Evaluate dictionary performance against the gold standard
classification_results <- evaluate_dictionary_performance(
  classified_df = dictionary_classification,
  gold_standard_df = gold_standard_df
)

# Run error analysis to identify false positives
error_analysis_results <- perform_binary_validation(
  tokens_object = main_corpus_processed$tokens,
  gold_standard_df = gold_standard_df,
  dictionary_object = refined_crisis_dictionary$dictionary
)

# Gather false positive documents
error_details_post <- error_analysis_results$details

#write.csv(refined_crisis_dictionary$dataframe, "data/crisis_keywords_final.csv", row.names = FALSE)

# 12-supervised_classification.R - Supervised classification with Naive Bayes ====
source("script/12-supervised_classification.R")

cv_results <- run_robust_naive_bayes(
  corpus_tokens = main_corpus_processed$tokens,
  gold_data = gold_standard_df,
  n_folds = 5
)

# 13-Semi-supervised_LDA.R - Semi-supervised validation and topic modeling ====
source("script/13-semi-supervised_TM.R")

lda_theme_results <- run_theme_seeded_lda(
  tokens_object = main_corpus_processed$tokens,
  classification_df = dictionary_classification,
  keywords_df = refined_crisis_dictionary$dataframe 
)

# Save
#saveRDS(lda_theme_results, "data/final_theme_model.rds")
#write_csv(lda_theme_results$doc_assignments, "data/final_theme_assignments.csv")

# 14-data_driven_TM.R - Data-driven Reseeded Topic Modeling ====
source("script/14-data_driven_TM.R")

# Run the Reseeded Model
final_tm_results <- run_reseeded_lda(
  tokens_object = main_corpus_processed$tokens,
  classification_df = dictionary_classification
)

# Save the FINAL artifacts
#saveRDS(final_tm_results, "data/final_reseeded_model.rds")
#write_csv(final_tm_results$doc_assignments, "data/final_topic_assignments.csv")
#write_csv(final_tm_results$topic_probabilities, "data/final_topic_probabilities.csv")

# Quick Inspection of the new topology
print(final_tm_results$model)

# 15-topic_analysis_and_viz.R - Temporal and Descriptive Analysis (Post-2008) ====
source("script/15-topic_analysis_and_viz.R")

company_fingerprint <- analysis_df |>
  filter(source_group %in% c("nestle s.a.", "danone", "unilever plc","coca-cola co.","mondelez international","pepsico inc.","general mills inc.")) |> # Adjust names based on your data
  count(source_group, topic_label) |>
  group_by(source_group) |>
  mutate(share = n / sum(n))

ggplot(company_fingerprint, aes(x = topic_label, y = share, fill = source_group)) +
  geom_bar(stat = "identity", position = "dodge") +
  coord_flip() +
  labs(title = "The Corporate Fingerprint: Framing Differences")

#15b-advanced_deep_dives.R - Corporate Fingerprints & Hegemonic Repair ====
source("script/15b-advanced_deep_dives.R")


# 16-inferential_analysis.R - The "Why" Question ====
source("script/16-inferential_analysis.R")

# Run the regression
reg_results <- run_inferential_stats(
  tokens_object = main_corpus_processed$tokens,
  topic_assignments = final_tm_results$doc_assignments,
  metadata_df = main_corpus_processed$cleaned_df
)

# 17-semantic_network_analysis.R - Semantic Network Analysis ====
source("script/17-semantic_network.R")
