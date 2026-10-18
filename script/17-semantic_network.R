# LOAD DATA & FILTER FOR CRISIS
if(!exists("main_corpus_processed")) stop("Load 'main_corpus_processed' first.")
if(!exists("dictionary_classification")) stop("Load 'dictionary_classification' first.")

# We only want to visualize the Structure of SCANDAL, not generic news.
crisis_doc_ids <- dictionary_classification |> 
  filter(dict_class == "Crisis") |> 
  pull(doc_id)

toks_crisis <- tokens_subset(main_corpus_processed$tokens, docnames(main_corpus_processed$tokens) %in% crisis_doc_ids) |>
  # Join multi-word anchors such as "supply chain" -> "supply_chain"
  tokens_compound(pattern = phrase("supply chain"))

# FEATURE SELECTION 
top_features <- names(topfeatures(dfm(toks_crisis), 60))

# Ensure our theoretical "anchors" are included even if they are rare
theoretical_anchors <- c("fraud", "bribe", "scandal", "contamination", "recall", 
                         "court", "lawsuit", "union", "strike", "sustainability", 
                         "ceo", "profit", "supply_chain")

network_features <- unique(c(top_features, theoretical_anchors))

# CREATE FEATURE CO-OCCURRENCE MATRIX (FCM)
# Context window = 10 words (standard for capturing semantic proximity)
toks_select <- tokens_select(toks_crisis, pattern = network_features)
fcm_crisis <- fcm(toks_select, context = "window", window = 10, count = "frequency", tri = FALSE)

# NETWORK CONSTRUCTION
# Build the igraph object directly from the co-occurrence matrix
# (textplot_network() returns a ggplot, which cannot be converted to igraph)
fcm_net <- fcm_select(fcm_crisis, pattern = network_features)

g <- graph_from_adjacency_matrix(
  as.matrix(fcm_net), mode = "max", weighted = TRUE, diag = FALSE
)

# Keep the stronger half of the edges (as min_freq = 0.5 did) and drop isolated nodes
g <- delete_edges(g, E(g)[weight < quantile(E(g)$weight, 0.5)])
g <- delete_vertices(g, V(g)[degree(g) == 0])

# CUSTOMIZATION 

V(g)$community <- case_when(
  V(g)$name %in% c("court", "lawsuit", "judge", "claim", "file", "legal", "settlement") ~ "Legal",
  V(g)$name %in% c("fraud", "bribe", "scandal", "misconduct", "allegation", "crime") ~ "Deviance",
  V(g)$name %in% c("union", "strike", "worker", "job", "labor", "wage") ~ "Labor",
  V(g)$name %in% c("cost", "price", "profit", "supply_chain", "market", "sales", "share") ~ "Operational",
  V(g)$name %in% c("contamination", "recall", "safety", "health", "product", "food") ~ "Event/Risk",
  TRUE ~ "General" # Default grey
)

# Set node sizes based on degree centrality (importance in the network)
V(g)$size <- degree(g) / max(degree(g)) * 10 

# 6. PLOT AND SAVE
png("output/fig_semantic_network.png", width = 1200, height = 1000, res = 150)

plot(g,
     layout = layout_with_fr(g), # Fruchterman-Reingold layout (force-directed)
     vertex.color = adjustcolor(c("Legal"="#D55E00", "Deviance"="#CC79A7", 
                                  "Labor"="#009E73", "Operational"="#0072B2", 
                                  "Event/Risk"="#E69F00", "General"="grey80")[V(g)$community], alpha.f = 0.8),
     vertex.frame.color = "white",
     vertex.label.color = "black",
     vertex.label.family = "sans",
     vertex.label.cex = 0.8,
     edge.color = adjustcolor("grey60", alpha.f = 0.3),
     main = "The Semantic Network of Corporate Crisis",
     sub = "Co-occurrence of key concepts in Crisis News (Window = 10)"
)

# Add Legend manually
legend("bottomleft", 
       legend = c("Legal Mechanism", "Deviance (Crime)", "Labor/Social", "Operational (Biz)", "Risk Event"),
       col = c("#D55E00", "#CC79A7", "#009E73", "#0072B2", "#E69F00"),
       pch = 19, pt.cex = 1.5, bty = "n", title = "Discursive Clusters")

dev.off()

cat("Semantic Network saved to output/fig_semantic_network.png\n")