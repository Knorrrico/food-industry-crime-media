#load libraries ===============================================================
library(tidyverse)
library(quanteda) 
library(quanteda.textstats) 
library(quanteda.textplots) 
library(quanteda.textmodels)
library(igraph)
library(ggraph)
library(seededlda)
library(LDAvis)
library(reshape2)
library(RColorBrewer)
library(patchwork)

# term frequency and keyness analysis ==========================================
term_freq <- as.data.frame(textstat_frequency(corpus_scandal$dfm))
term_freq <- term_freq[order(-term_freq$frequency), ]
head(term_freq)  

## wordcloud ===================================================================
textplot_wordcloud(corpus_food$dfm, 
                   min_count = 40, 
                   max_words = 100, 
                   color = brewer.pal(8, "Dark2"),
                   min_size = 1,  
                   max_size = 2.5)


## keyness analysis ============================================================
keyness_result <- textstat_keyness(dfm_grouped, target = "food")

## top n key terms 
top_keyness <- head(keyness_result, 20)

ggplot(top_keyness, aes(x = reorder(feature, -n_target), y = n_target)) +
  geom_point() + 
  theme(axis.text.x = element_text(angle = 90, hjust = 1)) +
  xlab("Feature") +
  ylab("Frequency") +
  ggtitle("Top 20 Key Terms in 'Food' Articles")

## visualize keyness
textplot_keyness(keyness_result)

# term over time plot ==========================================================
plot_term_over_time <- function(dfm_corpus, keyword) {
  
  # change date column to POSIXct
  docvars(dfm_corpus, "date") <- as.POSIXct(docvars(dfm_corpus, "date"))
  
  # group by month
  dfm_by_month <- dfm_group(dfm_corpus, 
                            groups = format(docvars(dfm_corpus, "date"), "%Y-%m"))
  
  # get frequency of keyword over time
  token_frequency_over_time <- dfm_by_month[, keyword]
  
  # convert to data frame
  token_freq_df <- convert(token_frequency_over_time, to = "data.frame")
  
  # convert doc_id back to date format
  token_freq_df$doc_id <- as.Date(paste0(token_freq_df$doc_id, "-01"), format = "%Y-%m-%d")
  
  ggplot(token_freq_df, aes(x = doc_id, y = as.numeric(!!sym(keyword)), group = 1)) +
    geom_line(color = "black", size = 0.7) +  
    geom_smooth(method = "gam", formula = y ~ s(x, bs = "cs"), color = "blue", se = FALSE, size = 0.8) +  
    xlab("Date") +
    ylab(paste("Frequency of '", keyword, "'", sep = "")) +
    theme_minimal() +
    scale_x_date(date_labels = "%b %Y", date_breaks = "3 month") +  
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1),  
      panel.grid.major = element_line(color = "gray80"),  
      panel.grid.minor = element_blank(),  
      panel.background = element_rect(fill = "white"),  
      plot.title = element_text(hjust = 0.5, size = 14, face = "bold")  
    )
}

plot_term_over_time(corpus_food$dfm, "scandal")

#n-gram network ===============================================================
# get bigram frequencies
tokens_bigrams <- tokens_ngrams(corpus_food$tokens, n = 2)
dfm_bigrams <- dfm(tokens_bigrams)
bigram_freq <- textstat_frequency(dfm_bigrams)

# filter top 100 bigrams
top_bigrams <- bigram_freq[order(-bigram_freq$frequency), ][1:100, ]

# create edges for bigram network
bigram_edges <- data.frame(
  from = sub("_.*", "", top_bigrams$feature),
  to = sub(".*_", "", top_bigrams$feature),
  weight = top_bigrams$frequency
)

# create graph from edges
bigram_graph <- graph_from_data_frame(bigram_edges, directed = FALSE)

# plot bigram network
set.seed(123)
ggraph(bigram_graph, layout = "kk") +
  geom_edge_link(aes(edge_alpha = weight, edge_width = weight), color = "grey", show.legend = FALSE) +
  geom_node_point(color = "skyblue", size = 5) +
  geom_node_text(aes(label = name), repel = TRUE, size = 3) +
  theme_void() +
  labs(title = "") +
  theme(
    plot.title = element_text(hjust = 0.5, size = 14, face = "bold")
  ) +
  ggraph::theme_graph() +
  coord_fixed()


# find words related to keyterms ===============================================
related_keyterms <- function(corpus_tokens, keyterms, window_size = 10) {
  
  # keep tokens within window_size of keyterms
  tokens_inside <- tokens_keep(corpus_tokens, pattern = keyterms, window = window_size)
  
  # remove keyterms from tokens_inside
  tokens_inside <- tokens_remove(tokens_inside, pattern = keyterms)
  
  # remove tokens within window_size of keyterms
  tokens_outside <- tokens_remove(corpus_tokens, pattern = keyterms, window = window_size)
  
  # create DFMs
  dfm_inside <- dfm(tokens_inside)
  dfm_outside <- dfm(tokens_outside)
  
  # perform keyness analysis
  related_to_keyterms <- textstat_keyness(rbind(dfm_inside, dfm_outside),
                                          target = seq_len(ndoc(dfm_inside)))
  
  return(related_to_keyterms)
}

result <- related_keyterms(corpus_food$tokens, "adulteration")

head(result, 50)

#topic modeling ==============================================================
#test different number of topics
#define a range of k values
k_values <- seq(2, 10, by = 2)

perplexities <- numeric(length(k_values))
divergences <- numeric(length(k_values))

dfm_topics <- corpus_food$dfm |>
  dfm_trim(min_termfreq = 0.80, termfreq_type = "quantile",
           max_docfreq = 0.10, docfreq_type = "prop")

# loop over different k values
for (i in seq_along(k_values)) {
  k <- k_values[i]
  
  set.seed(2023)
  
  lda_model <- textmodel_lda(dfm_topics, k = k)
  
  # calculate perplexity, divergence
  perplexities[i] <- perplexity(lda_model)
  divergences[i] <- divergence(lda_model)
}

results <- data.frame(k = k_values, perplexity = perplexities, divergence = divergences)

# plot perplexity over different k values
plot_perplexity <- ggplot(results, aes(x = k, y = perplexity)) +
  geom_line() +
  geom_point() +
  xlab("Number of Topics (k)") +
  ylab("Perplexity")

# plot divergence over different k values
plot_divergence <- ggplot(results, aes(x = k, y = divergence)) +
  geom_line() +
  geom_point() +
  xlab("Number of Topics (k)") +
  ylab("Divergence")

# combine plots
plot_perplexity + plot_divergence

#visual comparison of distribution of topics in data_food ====================

# topics k = 10
set.seed(2023)
topics_lda <- textmodel_lda(dfm_topics, k = 10)

# top terms for each topic
terms_lda <- terms(topics_lda, 100)

# assign topics to documents
topics_document <- topics(topics_lda)

# topics as a data frame
lda_topics_df <- data.frame(id = names(topics_document), topic = topics_document)

# assign topic names
topic_names <- c(
  "Lebensmittelhygiene und -kontrolle",  
  "Umwelt, Klima und Primärsektor",  
  "Ernährung, Medizin und Erkrankung",  
  "Nachhaltigkeit und Wirtschaft",  
  "(Illegaler) Lebensmittelimport und -export", 
  "Verschiedenes",  
  "EU/UK Post-Brexit Handel",  
  "Sport und (Anti)-Doping",  
  "Indien und Südostasien",  
  "Argentinische Politik"  
)

colnames(terms_lda) <- topic_names
lda_topics_df$topic_name <- topic_names[lda_topics_df$topic]

# merge topics with original data by id
merged_topic <- left_join(data_food, lda_topics_df, by = "id")

# topic distribution
topic_distributions <- topics(topics_lda)
topic_counts <- table(topic_distributions)
topic_percentages <- prop.table(topic_counts) * 100
topic_df <- data.frame(
  Topic = names(topic_percentages),
  Percentage = as.numeric(topic_percentages)
)

# pie chart of topic distribution
ggplot(topic_df, aes(x = "", y = Percentage, fill = topic_names)) +
  geom_bar(width = 1, stat = "identity") +
  coord_polar("y", start = 0) +
  theme_void() +
  ggtitle("Topic Distribution in LDA Model") +
  theme(legend.position = "right") +
  labs(fill = "Themen")


