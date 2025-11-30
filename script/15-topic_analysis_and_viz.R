# 15-topic_analysis_and_viz.R - Temporal and Descriptive Analysis (Post-2008) ====
# Dependencies: tidyverse, lubridate, ggplot2, data.table

library(tidyverse)
library(lubridate)
library(data.table)

# 1. MERGE TOPICS WITH METADATA
# We need to link the doc_id from the model back to the date/source in data_news

# Load artifacts if not in environment
if(!exists("final_tm_results")) final_tm_results <- readRDS("data/final_reseeded_model.rds")
if(!exists("main_corpus_processed")) stop("Load main_corpus_processed first.")

# Extract assignments
topic_assignments <- final_tm_results$doc_assignments

# Join with original metadata (cleaned_df from Script 05) and FILTER for 2008+
analysis_df <- main_corpus_processed$cleaned_df |>
  inner_join(topic_assignments, by = "doc_id") |>
  mutate(
    date_clean = ymd(date),
    year = year(date_clean),
    month_date = floor_date(date_clean, "month"),
    # Create a simplified "Topic Label" for plotting
    topic_label = str_replace_all(final_topic, "_", " ")
  ) |>
  filter(year >= 2008) # <--- THE CRITICAL CUT-OFF POINT

cat(paste0("Analysis restricted to 2008-Present. Total documents: ", nrow(analysis_df), "\n"))

# 2. TABLE 1: TOPIC PREVALENCE
# Which frames are dominant in the discourse?

topic_counts <- analysis_df |>
  count(topic_label) |>
  mutate(percentage = n / sum(n) * 100) |>
  arrange(desc(n))

print(knitr::kable(topic_counts, digits = 1, caption = "Prevalence of Crisis Frames (2008-2024)"))
write_csv(topic_counts, "output/table_topic_prevalence.csv")

# 3. VISUALIZATION: FRAMES OVER TIME (The "Agenda Setting" Plot)

topic_timeline <- analysis_df |>
  count(month_date, topic_label) |>
  group_by(month_date) |>
  mutate(share = n / sum(n)) |> # Calculate 'Share of Voice' per month
  ungroup() |>
  filter(!is.na(month_date))

# Plot A: Absolute Volume (With 2008 Start)
p_vol <- ggplot(topic_timeline, aes(x = month_date, y = n, color = topic_label)) +
  geom_line(alpha = 0.7) +
  geom_smooth(se = FALSE, size = 0.5, span = 0.2) +
  facet_wrap(~topic_label, scales = "free_y", ncol = 3) + 
  theme_minimal() +
  labs(
    title = "Evolution of Corporate Crisis Frames (2008-2024)",
    subtitle = "Monthly Article Volume by Topic",
    x = "Year", y = "Number of Articles", color = "Frame"
  ) +
  theme(legend.position = "none")

print(p_vol)
ggsave("output/fig_topic_evolution_absolute.png", p_vol, width = 12, height = 8)

# Plot B: Streamgraph (Share of Voice)
# This will now look much cleaner without the pre-2008 gap
p_stream <- ggplot(topic_timeline, aes(x = month_date, y = share, fill = topic_label)) +
  geom_area(alpha = 0.8, color = "white", size = 0.1) +
  scale_y_continuous(labels = scales::percent) +
  theme_minimal() +
  scale_fill_brewer(palette = "Set2") + # Better color palette for 7 topics
  labs(
    title = "The Displacement of Crisis Frames",
    subtitle = "Relative Share of Voice (Agenda Setting)",
    x = "Year", y = "Share of Coverage", fill = "Frame"
  )

print(p_stream)
ggsave("output/fig_topic_streamgraph.png", p_stream, width = 12, height = 6)

# 4. SOURCE ANALYSIS: WHO DRIVES WHICH TOPIC?

top_sources <- analysis_df |> count(source) |> slice_max(n, n = 15) |> pull(source)

source_heatmap <- analysis_df |>
  filter(source %in% top_sources) |>
  count(source, topic_label) |>
  group_by(source) |>
  mutate(prop = n / sum(n)) |> # Normalize by source volume
  ungroup()

p_source <- ggplot(source_heatmap, aes(x = topic_label, y = source, fill = prop)) +
  geom_tile() +
  scale_fill_viridis_c(labels = scales::percent, option = "magma") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(
    title = "Media Framing Bias",
    subtitle = "Proportion of Source Coverage dedicated to each Topic",
    x = "Frame", y = "Source", fill = "Frequency"
  )

print(p_source)
ggsave("output/fig_source_bias.png", p_source, width = 10, height = 8)

cat("\nAnalysis Complete. Check /output folder for graphs.\n")