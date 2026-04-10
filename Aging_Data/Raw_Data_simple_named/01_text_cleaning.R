# =============================================================================
# 01_TEXT_CLEANING.R
#
# Purpose: Clean raw text files (01.txt to 20.txt) in folder '0_Raw_Texts/'
# Output: Cleaned text files saved in '1_Cleaned_Texts/' as '01_cleaned.txt', etc.
#
# Cleaning Steps:
#   - Fix encoding issues (UTF-8) — must be first
#   - Remove HTML tags
#   - Remove special characters (keep basic punctuation: .,!?;:()'"-)
#   - Normalize whitespace (collapse multiple spaces, trim lines)
#   - Convert to lowercase (for English text)
#   - Remove non-printable/control characters
#   - Remove empty lines
#
# Author: XIA Weihao
# Date: 2026-03-27
# Fixed: 2026-04-10
# =============================================================================

# Load required libraries
library(stringr)    # For string manipulation
library(tm)         # For text mining utilities

# Set working directory
setwd("d:/Desktop/R_processing/Aging_Data/Raw_Data_simple_named")

# Define input and output directories
input_dir  <- "d:/Desktop/R_processing/Aging_Data/Raw_Data_simple_named"
output_dir <- "1_Cleaned_Texts"

# Create output directory if it does not exist
if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
  message("Created output directory: ", output_dir)
}

# Get list of all .txt files in input directory
file_list <- list.files(path = input_dir, pattern = "\\.txt$", full.names = TRUE)

# Sort files numerically by filename (01, 02, ..., 20)
# Fix: use file_path_sans_ext() to strip extension before converting to numeric
numeric_order <- suppressWarnings(
  as.numeric(tools::file_path_sans_ext(basename(file_list)))
)
file_list <- file_list[order(numeric_order, na.last = TRUE)]

# Loop through each file
for (file_path in file_list) {
  
  # Extract base filename without extension (e.g., "01")
  base_name <- tools::file_path_sans_ext(basename(file_path))
  
  # Read raw text content
  raw_text <- readLines(file_path, warn = FALSE, encoding = "UTF-8")
  
  # Combine lines into a single string for easier processing
  text_string <- paste(raw_text, collapse = " ")
  
  # --- CLEANING STEPS ---
  
  # Step 1. Fix encoding FIRST to prevent gsub() crashes on invalid characters
  text_string <- iconv(text_string, from = "UTF-8", to = "UTF-8", sub = "byte")
  
  # Step 2. Remove HTML tags (if any)
  text_string <- gsub("<[^>]+>", "", text_string, perl = TRUE)
  
  # Step 3. Remove special characters; keep letters, digits, and basic punctuation
  text_string <- gsub("[^[:alnum:][:space:].!,?;:()'\"\\-]", "", text_string, perl = TRUE)
  
  # Step 4. Normalize whitespace: collapse multiple spaces/tabs/newlines into one space
  text_string <- gsub("\\s+", " ", text_string, perl = TRUE)
  
  # Step 5. Trim leading and trailing whitespace
  text_string <- trimws(text_string)
  
  # Step 6. Convert to lowercase
  text_string <- tolower(text_string)
  
  # Step 7. Remove non-printable control characters
  text_string <- gsub("[[:cntrl:]]", "", text_string, perl = TRUE)
  
  # --- END CLEANING ---
  
  # Save cleaned text to output directory
  output_file <- file.path(output_dir, paste0(base_name, "_cleaned.txt"))
  writeLines(text_string, con = output_file, useBytes = TRUE)
  
  # Print progress
  message("Cleaned and saved: ", basename(output_file))
}

message("All files cleaned successfully!")