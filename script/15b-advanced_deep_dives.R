# Load Data
if(!exists("analysis_df")) stop("Run Script 15 first to generate 'analysis_df'")

top_companies <- analysis_df |>
  filter(!is.na(source_group) & source_group != "") |>
  count(source_group, sort = TRUE) |>
  slice_max(n, n = 5) |>
  pull(source_group)

company_framing <- analysis_df |>
  filter(source_group %in% top_companies) |>
  count(source_group, topic_label) |>
  group_by(source_group) |>
  mutate(share = n / sum(n)) |>
  ungroup()

# Plot: Corporate Fingerprint
p_corp <- ggplot(company_framing, aes(x = topic_label, y = share, fill = topic_label)) +
  geom_bar(stat = "identity") +
  facet_wrap(~source_group, ncol = 1, strip.position = "right") +
  coord_flip() +
  scale_y_continuous(labels = scales::percent) +
  theme_minimal() +
  theme(legend.position = "none") +
  labs(title = "The Corporate Fingerprint",
       subtitle = "How different corporations are framed by the media",
       x = NULL, y = "Share of Coverage")

print(p_corp)
#ggsave("output/fig_deep_dive_corporate_fingerprint.png", p_corp, height = 10, width = 8)


# Lagged Relationship: Deviance vs. Sustainability ----------------

# Aggregation by Month
monthly_topics <- analysis_df |>
  count(month_date, topic_label) |>
  group_by(month_date) |>
  mutate(share = n / sum(n)) |>
  ungroup() |>
  select(month_date, topic_label, share) |>
  pivot_wider(names_from = topic_label, values_from = share, values_fill = 0)

# Normalize (Z-Score) to compare trends on same scale
monthly_z <- monthly_topics |>
  mutate(across(where(is.numeric), ~scale(.)[,1]))

# Plot Overlay: Deviance vs. Sustainability
p_shield <- ggplot(monthly_z, aes(x = month_date)) +
  geom_line(aes(y = `Organizational Deviance`, color = "Scandal (Deviance)"), alpha = 0.6) +
  geom_line(aes(y = Sustainability, color = "Repair (Sustainability)"), size = 1) +
  scale_color_manual(values = c("Scandal (Deviance)" = "red", "Repair (Sustainability)" = "darkgreen")) +
  theme_minimal() +
  labs(title = "Hegemonic Repair: The Shielding Effect",
       subtitle = "Does Sustainability coverage rise when Scandal coverage spikes?",
       x = "Year", y = "Normalized Frequency (Z-Score)", color = "Frame") +
  theme(legend.position = "bottom")

print(p_shield)
ggsave("output/fig_deep_dive_shielding.png", p_shield, width = 12, height = 6)


# GLOBAL NORTH vs. SOUTH (Epistemology of Harm) -----------------------------

# Inspect top sources to categorize
print(unique(analysis_df$source)[1:20])

# DEFINE YOUR LISTS (User Input Required)
# Example categorization - PLEASE ADJUST based on your actual source list
sources_global_north <- c("Financial Times", "The Times", "The New York Times", 
                          "The Guardian", "Wall Street Journal", "Reuters", "Bloomberg")
sources_global_south <- c("Times of India", "MINT", "Al Jazeera", "South China Morning Post", 
                          "The Hindu", "Africa News", "The Nation")

# Create Category Column
geo_df <- analysis_df |>
  mutate(geo_origin = case_when(
    source %in% sources_global_north ~ "Global North / Financial",
    source %in% sources_global_south ~ "Global South / Critical",
    TRUE ~ "Other"
  )) |>
  filter(geo_origin != "Other")

# Analysis A: Probability of "Deviance" Frame
geo_topic <- geo_df |>
  count(geo_origin, topic_label) |>
  group_by(geo_origin) |>
  mutate(share = n / sum(n)) |>
  filter(topic_label == "Organizational Deviance")

print(geo_topic)

# Analysis B: Sentiment Difference
geo_sent <- geo_df |>
  # Need sentiment score from Script 16 (or recalculate quickly here)
  mutate(sent_dummy =  0.159) # Placeholder if Script 16 not loaded

# Plot Comparison
p_geo <- ggplot(geo_topic, aes(x = geo_origin, y = share, fill = geo_origin)) +
  geom_col(width = 0.6) +
  scale_y_continuous(labels = scales::percent) +
  theme_minimal() +
  labs(title = "The Epistemology of Harm",
       subtitle = "Share of coverage devoted to 'Organizational Deviance'",
       x = NULL, y = "Percentage of Articles", fill = "Region")

print(p_geo)
#ggsave("output/fig_deep_dive_north_south.png", p_geo)