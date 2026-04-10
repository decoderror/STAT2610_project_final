# =============================================================================
# 02_TOKENIZATION.R
# 
# Purpose: Tokenize cleaned English text files from '1_Cleaned_Texts/'
# Input: Cleaned text files (01_cleaned.txt, 02_cleaned.txt...)
# Output: Tokenized data and word frequency statistics in '2_Tokenized_Data/'
# 
# Features:
#   - English tokenization (space/punctuation-based)
#   - Word frequency analysis
#   - Individual and aggregated output files
#   - Comprehensive error handling and progress tracking
# 
# Author: [XIA Weihao]
# Date: 2025-03-27
# Version: 1.0
# =============================================================================

# Load required packages
library(stringr)    # For string manipulation and regular expressions
library(readr)      # For efficient file reading/writing
library(dplyr)      # For data manipulation and summarization

# =============================================================================
# CONFIGURATION SECTION
# =============================================================================

# Set working directory (project root)
setwd("D:/Desktop/R_Processing/Aging_Data")

# Define input and output directories
input_dir <-input_dir <- "Data_cleaning/1_Cleaned_Texts"  
output_dir <- "2_Tokenized_Data"   # Directory for tokenization outputs

# =============================================================================
# DIRECTORY SETUP
# =============================================================================

# Create output directory if it does not exist
if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
  message("✅ Created output directory: ", output_dir)
}

# =============================================================================
# FILE DISCOVERY
# =============================================================================

# Get all cleaned text files
cleaned_files <- list.files(
  path = input_dir, 
  pattern = "_cleaned\\.txt$", 
  full.names = TRUE
)

# Sort files numerically (01, 02, ..., 20)
file_numbers <- as.numeric(gsub("\\D", "", basename(cleaned_files)))
cleaned_files <- cleaned_files[order(file_numbers)]

# Validate file discovery
if (length(cleaned_files) == 0) {
  stop("❌ No cleaned text files found in: ", input_dir)
}

message("📁 Found ", length(cleaned_files), " cleaned text files")

# =============================================================================
# TOKENIZATION FUNCTIONS
# =============================================================================

#' Tokenize English text
#'
#' @param text Character string containing text to tokenize
#' @return Character vector of tokens (words)
#' @examples
#' tokens <- tokenize_english("This is sample text.")
tokenize_english <- function(text) {
  # Split text on non-alphanumeric characters (punctuation, spaces, etc.)
  tokens <- str_split(text, "[^[:alnum:]]+")[[1]]
  
  # Remove empty strings resulting from multiple separators
  tokens <- tokens[tokens != ""]
  
  return(tokens)
}

#' Calculate word frequency statistics
#'
#' @param tokens Character vector of tokens
#' @param file_id File identifier for tracking
#' @return Data frame with token frequency counts
#' @examples
#' freq_df <- calculate_word_freq(c("the", "the", "cat"), "01")
calculate_word_frequency <- function(tokens, file_id) {
  frequency_table <- table(tokens)
  
  freq_df <- data.frame(
    token = names(frequency_table),
    frequency = as.numeric(frequency_table),
    file_id = file_id,
    stringsAsFactors = FALSE
  ) %>%
    arrange(desc(frequency))
  
  return(freq_df)
}

# =============================================================================
# PROCESSING PIPELINE
# =============================================================================

# Initialize lists to store aggregated results
all_tokens_list <- list()
all_frequency_list <- list()

message("🔄 Starting tokenization process...")

# Process each cleaned text file
for (file_path in cleaned_files) {
  
  # Extract file identifiers
  base_name <- tools::file_path_sans_ext(basename(file_path))
  file_id <- gsub("_cleaned", "", base_name)
  
  message("🔤 Tokenizing: ", basename(file_path))
  
  # ===========================================================================
  # FILE READING AND VALIDATION
  # ===========================================================================
  
  # Read cleaned text with error handling
  text_content <- tryCatch({
    read_lines(file_path, locale = locale(encoding = "UTF-8"))
  }, error = function(e) {
    message("❌ Error reading file: ", basename(file_path))
    return(character(0))
  })
  
  # Check if file reading was successful
  if (length(text_content) == 0) {
    message("⚠️  Skipping empty or unreadable file: ", basename(file_path))
    next
  }
  
  # Combine lines into single string
  text_string <- paste(text_content, collapse = " ")
  
  # Validate text content
  if (nchar(text_string) == 0) {
    message("⚠️  Empty content in file: ", basename(file_path))
    next
  }
  
  # ===========================================================================
  # TOKENIZATION EXECUTION
  # ===========================================================================
  
  # Perform tokenization
  tokens <- tokenize_english(text_string)
  
  # Validate tokenization results
  if (length(tokens) == 0) {
    message("⚠️  No tokens extracted from: ", basename(file_path))
    next
  }
  
  # ===========================================================================
  # DATA ORGANIZATION AND EXPORT
  # ===========================================================================
  
  # Create comprehensive tokens data frame
  tokens_df <- data.frame(
    file_id = file_id,
    token = tokens,
    token_length = nchar(tokens),
    stringsAsFactors = FALSE
  ) %>%
    filter(token_length > 0)  # Remove zero-length tokens
  
  # Calculate word frequency statistics
  freq_df <- calculate_word_frequency(tokens, file_id)
  
  # ===========================================================================
  # INDIVIDUAL FILE EXPORT
  # ===========================================================================
  
  # Export complete token list for this file
  tokens_output_file <- file.path(output_dir, paste0(file_id, "_tokens.csv"))
  write_csv(tokens_df, tokens_output_file)
  
  # Export frequency statistics for this file
  freq_output_file <- file.path(output_dir, paste0(file_id, "_wordfreq.csv"))
  write_csv(freq_df, freq_output_file)
  
  # ===========================================================================
  # AGGREGATION FOR GLOBAL ANALYSIS
  # ===========================================================================
  
  # Store results for later aggregation
  all_tokens_list[[file_id]] <- tokens_df
  all_frequency_list[[file_id]] <- freq_df
  
  message("✅ Completed: ", basename(file_path), 
          " (", length(tokens), " tokens)")
}

# =============================================================================
# GLOBAL DATA AGGREGATION
# =============================================================================

if (length(all_tokens_list) > 0) {
  
  # Combine all tokens into single data frame
  all_tokens_df <- bind_rows(all_tokens_list)
  
  # Combine all frequency statistics
  all_freq_df <- bind_rows(all_frequency_list)
  
  # Calculate global frequency (across all files)
  global_freq <- all_freq_df %>%
    group_by(token) %>%
    summarise(
      total_frequency = sum(frequency),
      files_appearing = n_distinct(file_id),
      .groups = "drop"
    ) %>%
    arrange(desc(total_frequency))
  
  # ===========================================================================
  # GLOBAL DATA EXPORT
  # ===========================================================================
  
  # Export comprehensive results
  write_csv(all_tokens_df, file.path(output_dir, "ALL_TOKENS.csv"))
  write_csv(all_freq_df, file.path(output_dir, "ALL_FILE_FREQUENCIES.csv"))
  write_csv(global_freq, file.path(output_dir, "GLOBAL_WORD_FREQUENCY.csv"))
  
  message("📊 Global results exported:")
  message("   - ALL_TOKENS.csv (Complete token inventory)")
  message("   - ALL_FILE_FREQUENCIES.csv (Per-file frequency counts)")
  message("   - GLOBAL_WORD_FREQUENCY.csv (Cross-file aggregated frequencies)")
}

# =============================================================================
# PROCESS SUMMARY AND VALIDATION
# =============================================================================

# Generate comprehensive summary
processed_count <- length(all_tokens_list)
total_tokens <- if (exists("all_tokens_df")) nrow(all_tokens_df) else 0
unique_words <- if (exists("global_freq")) nrow(global_freq) else 0

message("\n" + strrep("=", 50))
message("📈 TOKENIZATION PROCESS COMPLETE")
message(strrep("=", 50))
message("📁 Files processed: ", processed_count, " of ", length(cleaned_files))
message("🔤 Total tokens extracted: ", format(total_tokens, big.mark = ","))
message("💬 Unique words identified: ", format(unique_words, big.mark = ","))
message("📂 Output directory: ", output_dir)

# Display top 10 most frequent words globally
if (exists("global_freq") && nrow(global_freq) > 0) {
  message("\n🔝 TOP 10 MOST FREQUENT WORDS:")
  top_words <- head(global_freq, 10)
  print(top_words)
}

message("✅ Tokenization pipeline executed successfully!")