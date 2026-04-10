# =============================================================================
# 01_TEXT_CLEANING.R
# 
# Purpose: Clean raw text files (01.txt to 20.txt) in folder '0_Raw_Texts/'
# Output: Cleaned text files saved in '1_Cleaned_Texts/' as '01_cleaned.txt', etc.
# 
# Cleaning Steps:
#   - Remove HTML tags
#   - Remove special characters (keep basic punctuation: .,!?;:()'"-)
#   - Normalize whitespace (collapse multiple spaces, trim lines)
#   - Convert to lowercase (for English text)
#   - Remove non-printable/control characters
#   - Handle encoding issues (UTF-8)
#   - Remove empty lines
#
# Author: XIA Weihao
# Date: 2026-03-27
# =============================================================================

# Load required libraries
library(stringr)    # For string manipulation
library(tm)         # For text mining utilities
library(qdap)       # For advanced text cleaning (optional but helpful)

# Set working directory 
setwd("d:/Desktop/R_processing/Aging_Data/Raw_Data")

# Define input and output directories
input_dir  <- "d:/Desktop/R_processing/Aging_Data/Raw_Data"
output_dir <- "1_Cleaned_Texts"

# Create output directory if it doesn't exist
if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
  message("Created output directory: ", output_dir)
}

# Get list of all .txt files in input directory
file_list <- list.files(path = input_dir, pattern = "\\.txt$", full.names = TRUE)

# Optional: Sort files numerically (01, 02, ..., 20)
file_list <- file_list[order(as.numeric(basename(file_list)))]

# Loop through each file
for (file_path in file_list) {
  
  # Extract base filename without extension (e.g., "01")
  base_name <- tools::file_path_sans_ext(basename(file_path))
  
  # Read raw text content
  raw_text <- readLines(file_path, warn = FALSE, encoding = "UTF-8")
  
  # Combine lines into single string for easier processing
  text_string <- paste(raw_text, collapse = " ")
  
  # --- CLEANING STEPS ---
  
  # 1. Remove HTML tags (if any)
  text_string <- gsub("<[^>]+>", "", text_string)
  
  # 2. Remove special characters EXCEPT basic punctuation (.,!?;:()'"-)
  # Keep letters, digits, and basic punctuation
  text_string <- gsub("[^[:alnum:][:space:].!,?;:()'\"]", "", text_string)
  
  # 3. Normalize whitespace: collapse multiple spaces, tabs, newlines into single space
  text_string <- gsub("\\s+", " ", text_string)
  
  # 4. Trim leading/trailing whitespace
  text_string <- trimws(text_string)
  
  # 5. Convert to lowercase (for English text)
  text_string <- tolower(text_string)
  
  # 6. Remove non-printable/control characters (keep only printable ASCII + common Unicode)
  text_string <- iconv(text_string, to = "UTF-8", sub = " ")  # Replace invalid chars with space
  text_string <- gsub("[\\x00-\\x1F\\x7F]", "", text_string)  # Remove control chars
  
  # 7. Remove empty lines (if any remain after cleaning)
  text_string <- gsub("
{2,}", "
", text_string)  # Collapse multiple newlines
  text_string <- gsub("^\\s*$
", "", text_string, perl = TRUE)  # Remove empty lines
  
  # --- END CLEANING ---
  
  # Save cleaned text to output directory
  output_file <- file.path(output_dir, paste0(base_name, "_cleaned.txt"))
  writeLines(text_string, con = output_file, useBytes = TRUE)
  
  # Print progress
  message("Cleaned and saved: ", basename(output_file))
}

message("All files cleaned successfully!")