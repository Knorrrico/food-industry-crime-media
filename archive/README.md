# Archive

Early drafts and exploratory scripts from the development of the analysis pipeline.
They are kept for transparency, so the evolution of the method stays traceable.

**These scripts are not part of the reproducible pipeline.** They are not maintained,
may reference file paths or objects that no longer exist, and are not called by
`script/00-main.R`. To reproduce the results, use the numbered scripts in [`script/`](../script/).

| File | What it was | Superseded by |
|---|---|---|
| `draft_parse_rtf_articles.R` | First RTF → TXT → CSV conversion of news articles via pandoc | `02-convert_files.R`, `03-parse_files.R` |
| `draft_load_lc_reference_corpora.R` | Loading and merging the sentence/source/link files of the reference corpora | `04-combine_LC_files.R` |
| `draft_preprocessing.R` | Early cleaning, deduplication and merging with company data | `05-preprocess_files.R` |
| `draft_descriptive_analysis.R` | Descriptive overview: articles per source, over time, by country | `15-topic_analysis_and_viz.R` |
| `draft_text_mining.R` | Term frequencies, keyness, word clouds, first topic models | `07`, `13`, `14`, `17` |
| `dictionary_exploration_v1.R` | First test of the crisis keyword dictionary on the article corpus | `06-refine_dictionary.R` |
| `dictionary_exploration_v2.R` | Same, with consistent document IDs | `06-refine_dictionary.R` |
| `dictionary_exploration_v3.R` | Same, with source handling for undated articles | `06-refine_dictionary.R` |
| `dictionary_exploration_v4_pruned_keywords.R` | Dictionary after removing overly general keywords | `06-refine_dictionary.R`, `09-validate_dictionary.R` |
