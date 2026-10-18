# 16-inferential_analysis.R - Explanatory Modeling ====
# Dependencies: quanteda, tidyverse, broom, jtools (for nice regression plots)
# install.packages("jtools") if needed

library(quanteda)
library(tidyverse)
library(broom)
library(jtools) 
library(ggstance) # Required for jtools plots

run_inferential_stats <- function(tokens_object, topic_assignments, metadata_df) {
  
  cat("\n=== STARTING INFERENTIAL ANALYSIS (Logistic Regression) ===\n")
  
  # 1. CALCULATE SENTIMENT (VALENCE)
  # We use the LSD2015 dictionary (standard for political/social texts)
  cat("Calculating sentiment scores...\n")
  
  dict_pol <- data_dictionary_LSD2015
  
  # Note: negations ("not") are removed with the stopwords in script 05,
  # so the negated LSD2015 patterns rarely match
  dfm_sent <- tokens_object |>
    tokens_lookup(dictionary = dict_pol) |>
    dfm() |>
    # keep all four LSD2015 keys as columns, even if one never matches
    dfm_match(features = names(dict_pol))
  
  # LSD2015 also has negated keys: "not good" counts as negative, "not bad" as positive
  sentiment_df <- convert(dfm_sent, to = "data.frame") |>
    as_tibble() |>
    mutate(
      negative = negative + neg_positive,
      positive = positive + neg_negative
    ) |>
    mutate(
      # Standard formula: (Pos - Neg) / Total (Normalized -1 to +1)
      # We add a small epsilon to denominator to prevent division by zero
      sentiment_score = (positive - negative) / (positive + negative + 0.01)
    ) |>
    select(doc_id, sentiment_score)
  
  # 2. PREPARE REGRESSION DATASET
  # Merge: Topics + Sentiment + Metadata
  
  reg_df <- metadata_df |>
    inner_join(topic_assignments, by = "doc_id") |>
    inner_join(sentiment_df, by = "doc_id") |>
    mutate(
      year = lubridate::year(date),
      # Create the Binary Dependent Variable
      # 1 = Scandal (Deviance), 0 = Disaster (Operational)
      # We filter out other topics to make this a clean "A vs B" test
      is_scandal = case_when(
        final_topic == "Organizational_Deviance" ~ 1,
        final_topic == "Operational_Crisis" ~ 0,
        TRUE ~ NA_real_ # Ignore other topics for this specific test
      )
    ) |>
    filter(!is.na(is_scandal)) |> # Keep only Scandal vs Operational docs
    filter(year >= 2008) # Consistency with previous analysis
  
  cat(paste0("Regression Sample: ", nrow(reg_df), " documents (Deviance vs Operational).\n"))
  
  # 3. RUN LOGISTIC REGRESSION
  # Model: Log-Odds(Scandal) ~ Sentiment + Source + Year
  
  # We focus on the Top 10 sources to avoid messy factor levels
  top_sources <- reg_df |> count(source) |> slice_max(n, n = 10) |> pull(source)
  reg_df_filtered <- reg_df |> filter(source %in% top_sources)
  
  cat("Fitting Logistic Regression Model...\n")
  model_glm <- glm(
    is_scandal ~ sentiment_score + source + year, 
    data = reg_df_filtered, 
    family = "binomial"
  )
  
  # 4. EXTRACT RESULTS (Odds Ratios)
  # Exponentiate coeff to get Odds Ratios (easier to interpret)
  tidy_results <- tidy(model_glm, exponentiate = TRUE, conf.int = TRUE) |>
    select(term, estimate, p.value, conf.low, conf.high) |>
    filter(term != "(Intercept)")
  
  print(knitr::kable(tidy_results, digits = 3, caption = "Logistic Regression Results (Odds Ratios)"))
  write_csv(tidy_results, "output/regression_results.csv")
  
  # 5. VISUALIZATION: EFFECT PLOT
  # Visualizing the impact of Sentiment on the Probability of being a Scandal
  
  p_effect <- effect_plot(model_glm, pred = sentiment_score, interval = TRUE, plot.points = FALSE) +
    labs(
      title = "Probability of 'Scandal' Framing by Sentiment",
      subtitle = "Controlling for Source and Year",
      x = "Sentiment Score (Negative <---> Positive)",
      y = "Predicted Probability of 'Organizational Deviance' Frame"
    ) +
    theme_minimal()
  
  print(p_effect)
  ggsave("output/fig_regression_effect.png", p_effect, width = 8, height = 6)
  
  cat("\nInferential Analysis Complete.\n")
  return(list(model = model_glm, results = tidy_results))
}