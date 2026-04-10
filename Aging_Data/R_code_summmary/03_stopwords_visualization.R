#Author: [Xia Weihao]
#Date: 2026-03-27
#Purpose: Remove stopwords from tokenized data and generate publication-ready visualizations
#Dependencies: Output from 02_tokenization.R
#Output: Filtered tokens (CSV), bar plots (PNG), and word clouds (PNG)
#============================================================
  #SECTION 1: LOAD REQUIRED PACKAGES
#============================================================
  
  library(tidytext)     # Text mining and stopword dictionaries

library(dplyr)        # Data manipulation

library(ggplot2)      # Data visualization

library(wordcloud)    # Word cloud generation

library(readr)        # CSV file I/O

library(RColorBrewer) # Color palettes

# SECTION 2: SET FILE PATHS AND CREATE DIRECTORIES

project_root <- "D:/Desktop/R_processing/Aging_Data/Data_cleaning"

cleaned_dir  <- file.path(project_root, "1_Cleaned_Texts")
token_dir    <- file.path(project_root, "2_Tokenized_Data")
stopword_dir <- file.path(project_root, "3_Stopword_Filtered")
figures_dir  <- file.path(project_root, "figures")

# Create output directories safely
for (dir_path in c(stopword_dir, figures_dir)) {
  if (!dir.exists(dir_path)) {
    dir.create(dir_path, recursive = TRUE, showWarnings = FALSE)
  }
}

#Print directory status

cat("Directory Status:\n")

cat("  Input token directory: ", token_dir, "\n")

cat("  Output data directory: ", stopword_dir, "\n")

cat("  Figures directory:     ", figures_dir, "\n\n")

#============================================================
#  SECTION 3: LOAD STOPWORDS DATASET
#============================================================
  
  data("stop_words")

cat("Stopwords loaded:\n")

cat("  Total unique stopwords: ", n_distinct(stop_words$word), "\n")

cat("  Lexicons included: ", unique(stop_words$lexicon), "\n\n")

#============================================================
#  SECTION 4: PROCESS INDIVIDUAL FILES
#============================================================
  
  token_files <- list.files(
    
    token_dir,
    
    pattern = "^[0-9]+_tokens\\.csv$",
    
    full.names = TRUE
    
  )

if (length(token_files) == 0) {
  
  stop("ERROR: No token files found in '", token_dir, "'. Please run 02_tokenization.R first.")
  
}

cat("Found ", length(token_files), " token file(s) to process:\n")

for (f in token_files) {
  
  cat("  - ", basename(f), "\n")
  
}

cat(paste0("\n", strrep("=", 60), "\n"))

for (file_path in token_files) {
  
  file_id <- gsub(".*/([0-9]+)_tokens\\.csv", "\\1", file_path)
  
  cat("Processing File ID:", file_id, "\n")
  
  cat("  Reading file:", basename(file_path), "\n")
  
  # Read token data
  token_data <- read_csv(file_path, show_col_types = FALSE)
  
  # Check required columns
  if (!"token" %in% colnames(token_data)) {
    warning("File ", file_id, ": Missing 'token' column. Skipping.")
    next
  }
  
  # Create word-count table (since count is missing)
  token_data <- token_data %>%
    count(token, name = "count") %>%
    rename(word = token)
  
  original_word_count <- nrow(token_data)
  
  original_total_freq <- sum(token_data$count)
  
  filtered_data <- token_data %>%
    
    anti_join(stop_words, by = "word")
  
  filtered_word_count <- nrow(filtered_data)
  
  filtered_total_freq <- sum(filtered_data$count)
  
  word_reduction  <- round((1 - filtered_word_count / original_word_count) * 100, 1)
  
  freq_reduction  <- round((1 - filtered_total_freq / original_total_freq) * 100, 1)
  
  cat("  Filtering results:\n")
  
  cat("    Original: ", original_word_count, " unique words, ", original_total_freq, " total frequency\n")
  
  cat("    Filtered: ", filtered_word_count, " unique words, ", filtered_total_freq, " total frequency\n")
  
  cat("    Reduction: ", word_reduction, "% words, ", freq_reduction, "% frequency removed\n")
  
  # ------------------------------------------------------------
  # Save filtered token data (robust version)
  # ------------------------------------------------------------
  output_file <- file.path(stopword_dir, paste0(file_id, "_filtered_tokens.csv"))
  
  tryCatch({
    
    # Clean word column (remove non-ASCII characters)
    filtered_data <- filtered_data %>%
      mutate(
        word = iconv(word, from = "UTF-8", to = "ASCII//TRANSLIT", sub = "")
      ) %>%
      filter(word != "")
    
    # Write CSV (UTF-8 safe)
    write_csv(
      filtered_data,
      output_file,
      quote = "all",
      na = ""
    )
    
    cat("  ✅ Saved filtered data:", basename(output_file), "\n")
    
  }, error = function(e) {
    cat("  ❌ ERROR: Failed to write", basename(output_file), "->", e$message, "\n")
  })
  
#  Bar plot
  
  top_20_words <- filtered_data %>%
    
    arrange(desc(count)) %>%
    
    head(20)
  
  bar_plot <- ggplot(top_20_words, aes(x = reorder(word, count), y = count)) +
    
    geom_col(fill = "steelblue", width = 0.7) +
    
    coord_flip() +
    
    labs(
      
      title = paste("Top 20 Significant Words - File", file_id),
      
      subtitle = paste("After stopword removal (", filtered_word_count, " unique words)"),
      
      x = "Word",
      
      y = "Frequency"
      
    ) +
    
    theme_minimal()
  
  ggsave(
    filename = file.path(figures_dir, "barplot_top20_file01.png"),
    plot = bar_plot,
    width = 12,
    height = 8,
    dpi = 300,
    create.dir = TRUE  
  )
  
  cat("  Created bar plot: barplot_top20_file", file_id, ".png\n")
  
#  Word cloud
  
  png(
    
    filename = file.path(figures_dir, paste0("wordcloud_file", file_id, ".png")),
    
    width = 1200,
    
    height = 800,
    
    res = 200,
    
    bg = "white"
    
  )
  
  wordcloud(
    
    words = filtered_data$word,
    
    freq = filtered_data$count,
    
    min.freq = 1,
    
    max.words = 150,
    
    random.order = FALSE,
    
    colors = brewer.pal(8, "Dark2")
    
  )
  
  dev.off()
  
  cat("  Created word cloud: wordcloud_file", file_id, ".png\n")
  
  cat(paste0("  ", strrep("-", 50), "\n"))
  
}

# ============================================================
# SECTION 5: OVERALL ANALYSIS
# ============================================================

cat(paste0("\n", strrep("=", 60), "\n"))
cat("CREATING OVERALL ANALYSIS FROM ALL FILES\n")
cat(paste0(strrep("=", 60), "\n"))

# List all filtered token files
filtered_files <- list.files(
  stopword_dir,
  pattern = "^[0-9]+_filtered_tokens\\.csv$",
  full.names = TRUE
)

if (length(filtered_files) == 0) {
  
  cat("WARNING: No filtered files found. Skipping overall analysis.\n")
  
} else {
  
  # Read and combine all filtered token files
  all_data <- filtered_files %>%
    lapply(function(f) {
      df <- read_csv(f, show_col_types = FALSE)
      file_id <- gsub(".*/([0-9]+)_filtered_tokens\\.csv", "\\1", f)
      df$source_file <- paste0("file_", file_id)
      return(df)
    }) %>%
    bind_rows()
  
  # Save combined dataset
  write_csv(all_data, file.path(stopword_dir, "all_filtered_tokens.csv"))
  
  # Calculate overall word frequencies
  overall_freq <- all_data %>%
    group_by(word) %>%
    summarise(total_count = sum(count, na.rm = TRUE)) %>%
    arrange(desc(total_count))
  
  # ------------------------------------------------------------
  # Overall bar plot (Top 20 words)
  # ------------------------------------------------------------
  top_20_overall <- overall_freq %>%
    slice_head(n = 20)
  
  overall_bar_plot <- ggplot(top_20_overall,
                             aes(x = reorder(word, total_count), y = total_count)) +
    geom_col(fill = "forestgreen", width = 0.7) +
    coord_flip() +
    labs(
      title = "Overall Top 20 Significant Words",
      subtitle = paste("Aggregated from", length(filtered_files), "files"),
      x = "Word",
      y = "Total Frequency"
    ) +
    theme_minimal()
  
  ggsave(
    filename = file.path(figures_dir, "barplot_overall_top20.png"),
    plot = overall_bar_plot,
    width = 14,
    height = 9,
    dpi = 300
  )
  
  cat("Created overall bar plot: barplot_overall_top20.png\n")
  
  # ------------------------------------------------------------
  # Overall word cloud
  # ------------------------------------------------------------
  png(
    filename = file.path(figures_dir, "wordcloud_overall.png"),
    width = 1400,
    height = 1000,
    res = 220,
    bg = "white"
  )
  
  wordcloud(
    words = overall_freq$word,
    freq = overall_freq$total_count,
    min.freq = 1,
    max.words = 200,
    random.order = FALSE,
    colors = brewer.pal(9, "Set1")
  )
  
  dev.off()
  
  cat("Created overall word cloud: wordcloud_overall.png\n")
}
  
#  Overall word cloud
  
  png(
    
    filename = file.path(figures_dir, "wordcloud_overall.png"),
    
    width = 1400,
    
    height = 1000,
    
    res = 220,
    
    bg = "white"
    
  )
  
  wordcloud(
    
    words = overall_freq$word,
    
    freq = overall_freq$total_count,
    
    min.freq = 1,
    
    max.words = 200,
    
    random.order = FALSE,
    
    colors = brewer.pal(9, "Set1")
    
  )
  
  dev.off()
  
  cat("Created overall word cloud: wordcloud_overall.png\n")
  


#============================================================
#  SECTION 6: FINAL SUMMARY
#============================================================
  
  cat(paste0("\n", strrep("=", 60), "\n"))

cat("PROCESSING COMPLETE - SUMMARY\n")

cat(paste0(strrep("=", 60), "\n"))

cat("Generated Files:\n")

cat("  Data files in '3_Stopword_Filtered/': ", length(list.files(stopword_dir)), "\n")

cat("  Figure files in 'figures/': ", length(list.files(figures_dir)), "\n")

cat("\nNext Steps:\n")

cat("1. Review the filtered tokens in '3_Stopword_Filtered/'\n")

cat("2. Check visualizations in 'figures/' folder\n")

cat("3. Proceed to topic modeling or further analysis\n")

cat(paste0("\n", strrep("-", 60), "\n"))

cat("Processing completed at: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")

cat(paste0(strrep("-", 60), "\n"))