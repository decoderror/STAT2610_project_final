# =============================================================================
# 04_ADVANCED_ANALYSIS.R
# Purpose: Advanced visualization and statistical analysis of cleaned text data
# Input: 3_Stopword_Filtered/all_filtered_tokens.csv
# Output: Comparative charts, statistical summaries, paper-ready figures
# =============================================================================

# Load required packages
library(tidyverse)
library(ggplot2)
library(scales)
library(RColorBrewer)
library(kableExtra)
library(ggpubr)
library(tidytext)

# Set working directory (root of your project)
project_root <- 'd:/Desktop/R_processing/Aging_Data'
setwd(project_root)

# Create output directories (match your screenshot)
output_dir <- "Data_cleaning/4_Visualizations_Analysis"
paper_assets <- "Data_cleaning/final_paper_assets"

dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(paper_assets, showWarnings = FALSE, recursive = TRUE)

# =============================================================================
# 1. LOAD AND PREPARE DATA WITH ADVANCED CLEANING
# =============================================================================

# Load the combined cleaned data from Step 3
raw_data <- read_csv("Data_cleaning/3_Stopword_Filtered/all_filtered_tokens.csv")

# =============================================================================
# ADVANCED CLEANING: Remove all noise (numbers, stopwords, metadata, single chars)
# =============================================================================

# Load comprehensive stopword lists
data(stop_words)  # From tidytext package

# Custom stopwords specific to your domain (add as needed)
custom_stopwords <- c(
  # Metadata/field names that appeared in your charts
  "file", "source_file", "count", "categ", "hrs", "kid", "children",
  "document", "id", "num", "page", "section", "table", "figure",
  # Common technical terms that may not be meaningful
  "data", "study", "research", "analysis", "result", "method",
  "model", "paper", "article", "journal", "volume", "issue"
)

# Combine all stopwords
all_stopwords <- unique(c(stop_words$word, custom_stopwords))

# Advanced cleaning pipeline
cleaned_data <- raw_data %>%
  # Step 1: Remove pure numbers (1, 2, 3, 123, etc.)
  filter(!str_detect(word, "^\\d+$")) %>%
  
  # Step 2: Remove single-character tokens (a, b, 1, 2, etc.)
  filter(nchar(word) > 2) %>%
  
  # Step 3: Remove standard and custom stopwords
  filter(!word %in% all_stopwords) %>%
  
  # Step 4: Keep only alphabetical words (remove mixed alphanumeric)
  filter(str_detect(word, "^[a-zA-Z]+$")) %>%
  
  # Step 5: Convert to lowercase for consistency
  mutate(word = str_to_lower(word)) %>%
  
  # Step 6: Remove very rare words (appearing only once)
  group_by(word) %>%
  filter(sum(count) > 1) %>%
  ungroup()

# Extract country/document identifiers from cleaned data
cleaned_data <- cleaned_data %>%
  mutate(
    country = str_extract(source_file, "^[A-Za-z]+"),
    document_num = as.numeric(str_extract(source_file, "\\d+"))
  )

# =============================================================================
# DATA QUALITY REPORT
# =============================================================================

cat("DATA CLEANING REPORT\n")
cat("====================\n")
cat("Original dataset size:", nrow(raw_data), "rows\n")
cat("After advanced cleaning:", nrow(cleaned_data), "rows\n")
cat("Noise reduction:", round((1 - nrow(cleaned_data)/nrow(raw_data)) * 100, 1), "%\n")
cat("Unique words remaining:", n_distinct(cleaned_data$word), "\n")
cat("Documents processed:", n_distinct(cleaned_data$source_file), "\n")
cat("Countries identified:", paste(unique(cleaned_data$country), collapse = ", "), "\n\n")

# Check top words after cleaning to verify quality
top_cleaned_words <- cleaned_data %>%
  group_by(word) %>%
  summarise(total_freq = sum(count)) %>%
  arrange(desc(total_freq)) %>%
  head(10)

cat("TOP 10 WORDS AFTER CLEANING (Should be meaningful):\n")
print(top_cleaned_words)
cat("\n")

# Use cleaned_data for all subsequent analysis
combined_data <- cleaned_data

# =============================================================================
# 2. COMPARATIVE ANALYSIS: ACROSS COUNTRIES/DOCUMENTS
# =============================================================================

# 2.1 Top words by country (comparative bar chart)
country_top_words <- combined_data %>%
  group_by(country, word) %>%
  summarise(total_freq = sum(count), .groups = "drop") %>%
  group_by(country) %>%
  slice_max(total_freq, n = 10) %>%
  ungroup()

# Create comparative visualization
p_country_comparison <- ggplot(country_top_words, 
                               aes(x = reorder_within(word, total_freq, country), 
                                   y = total_freq, 
                                   fill = country)) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~country, scales = "free_y", ncol = 2) +
  scale_x_reordered() +
  coord_flip() +
  labs(
    title = "Top 10 Words by Country (Aging Research Focus)",
    x = NULL,
    y = "Frequency",
    caption = "Based on analysis of cleaned academic texts"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 14, face = "bold"),
    strip.text = element_text(face = "bold")
  )

# Save high-resolution version
ggsave(file.path(output_dir, "country_comparison_top10.png"), 
       p_country_comparison, width = 12, height = 10, dpi = 300)

# 2.2 Word frequency distribution across documents
freq_distribution <- combined_data %>%
  group_by(source_file) %>%
  summarise(
    total_words = sum(count),
    unique_words = n_distinct(word),
    vocab_richness = unique_words / total_words
  )

p_distribution <- ggplot(freq_distribution, aes(x = total_words, y = unique_words)) +
  geom_point(aes(size = vocab_richness, color = vocab_richness), alpha = 0.7) +
  geom_smooth(method = "lm", se = FALSE, color = "gray40") +
  scale_color_viridis_c(name = "Vocabulary\nRichness") +
  labs(
    title = "Vocabulary Distribution Across Documents",
    subtitle = "Larger circles indicate higher vocabulary richness",
    x = "Total Words",
    y = "Unique Words"
  ) +
  theme_minimal()

ggsave(file.path(output_dir, "vocabulary_distribution.png"), 
       p_distribution, width = 10, height = 8, dpi = 300)

# =============================================================================
# 3. TEMPORAL/SEQUENTIAL ANALYSIS (If documents have order)
# =============================================================================

# 3.1 Word evolution across document sequence
sequential_analysis <- combined_data %>%
  group_by(document_num, word) %>%
  summarise(freq = sum(count), .groups = "drop") %>%
  group_by(word) %>%
  filter(sum(freq) > 20) %>%  # Only words appearing >20 times total
  ungroup()

# Heatmap of word frequency across documents
p_heatmap <- ggplot(sequential_analysis, 
                    aes(x = factor(document_num), y = reorder(word, freq), fill = freq)) +
  geom_tile() +
  scale_fill_viridis_c(name = "Frequency", trans = "log10") +
  labs(
    title = "Word Frequency Heatmap Across Document Sequence",
    x = "Document Number",
    y = NULL
  ) +
  theme_minimal() +
  theme(axis.text.y = element_text(size = 6))

ggsave(file.path(output_dir, "word_frequency_heatmap.png"), 
       p_heatmap, width = 14, height = 12, dpi = 300)

# =============================================================================
# 4. STATISTICAL SUMMARIES FOR PAPER METHODS SECTION
# =============================================================================

# 4.1 Descriptive statistics
stats_summary <- combined_data %>%
  group_by(source_file) %>%
  summarise(
    total_tokens = sum(count),
    unique_types = n_distinct(word),
    type_token_ratio = unique_types / total_tokens,
    most_frequent_word = word[which.max(count)],
    max_frequency = max(count)
  ) %>%
  arrange(source_file)

# Save statistical summary
write_csv(stats_summary, file.path(output_dir, "descriptive_statistics.csv"))

# 4.2 Overall corpus statistics
corpus_stats <- list(
  total_documents = n_distinct(combined_data$source_file),
  total_tokens = sum(combined_data$count),
  total_unique_words = n_distinct(combined_data$word),
  average_words_per_doc = mean(stats_summary$total_tokens),
  vocabulary_richness = n_distinct(combined_data$word) / sum(combined_data$count),
  processing_date = Sys.Date()
)

# Save corpus statistics
capture.output(corpus_stats, file.path(output_dir, "corpus_statistics.txt"))

# =============================================================================
# 5. PAPER-READY FIGURES (Journal Quality)
# =============================================================================

# 5.1 Main results figure (combine multiple plots)
figure_1 <- ggarrange(
  p_country_comparison + theme(plot.title = element_text(size = 12)),
  p_distribution + theme(plot.title = element_text(size = 12)),
  ncol = 1, nrow = 2,
  labels = c("A", "B"),
  heights = c(2, 1)
)

# Add overall title
figure_1 <- annotate_figure(figure_1,
                            top = text_grob("Text Analysis of Aging Research Literature", 
                                            face = "bold", size = 14))

ggsave(file.path(paper_assets, "figure_1_combined_analysis.png"), 
       figure_1, width = 12, height = 14, dpi = 600)

# 5.2 Statistical summary table (for paper appendix)
stats_table <- stats_summary %>%
  select(Document = source_file, 
         `Total Words` = total_tokens, 
         `Unique Words` = unique_types,
         `TTR` = type_token_ratio) %>%
  kable(format = "html", digits = 3) %>%
  kable_styling(bootstrap_options = c("striped", "hover"))

save_kable(stats_table, file.path(paper_assets, "statistical_summary_table.html"))

# =============================================================================
# 6. EXPORT CLEANED DATA FOR REPRODUCIBILITY
# =============================================================================

# Save final analysis dataset
write_csv(combined_data, file.path(paper_assets, "final_analysis_dataset.csv"))

# Save RData for future reproducibility
save(combined_data, stats_summary, corpus_stats, 
     file = file.path(paper_assets, "analysis_workspace.RData"))

# =============================================================================
# 7. GENERATE ANALYSIS REPORT
# =============================================================================

analysis_report <- paste(
  "TEXT ANALYSIS REPORT",
  "====================",
  paste("Generated:", Sys.Date()),
  paste("Total documents analyzed:", corpus_stats$total_documents),
  paste("Total tokens:", format(corpus_stats$total_tokens, big.mark = ",")),
  paste("Unique words:", format(corpus_stats$total_unique_words, big.mark = ",")),
  paste("Average words per document:", round(corpus_stats$average_words_per_doc, 1)),
  paste("Vocabulary richness:", round(corpus_stats$vocabulary_richness, 4)),
  "",
  "OUTPUT FILES CREATED:",
  "- Comparative analysis charts (country comparison, vocabulary distribution)",
  "- Statistical summaries for methods section", 
  "- Publication-ready figures (300-600 DPI)",
  "- Reproducibility datasets",
  "",
  "READY FOR PAPER SUBMISSION!",
  sep = "\n"
)

writeLines(analysis_report, file.path(output_dir, "analysis_report.txt"))

# =============================================================================
# COMPLETION MESSAGE
# =============================================================================

cat("\n", strrep("=", 60), "\n")
cat("STEP 4 COMPLETE: ADVANCED ANALYSIS & VISUALIZATION\n")
cat(strrep("=", 60), "\n")
cat("✅ Created comparative analysis charts\n")
cat("✅ Generated statistical summaries for paper methods\n")
cat("✅ Produced publication-ready figures (300-600 DPI)\n")
cat("✅ Saved reproducibility datasets\n")
cat("📁 Output folder: Data_cleaning/4_Visualizations_Analysis/\n")
cat("📄 Paper assets: Data_cleaning/final_paper_assets/\n")
cat("🎯 Your paper results are ready!\n")
cat("\n", strrep("=", 60), "\n")
cat("STEP 4 COMPLETE: ADVANCED ANALYSIS & VISUALIZATION\n")
cat(strrep("=", 60), "\n")
cat("✅ Created comparative analysis charts\n")
cat("✅ Generated statistical summaries for paper methods\n")
cat("✅ Produced publication-ready figures (300-600 DPI)\n")
cat("✅ Saved reproducibility datasets\n")
cat("📁 Output folder: Data_cleaning/4_Visualizations_Analysis/\n")
cat("📄 Paper assets: Data_cleaning/final_paper_assets/\n")
cat("🎯 Your paper results are ready!\n")