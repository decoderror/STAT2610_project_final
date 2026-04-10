# =============================================================================
# 05_STM_FINAL.R
#
# Purpose : Complete STM (Structural Topic Model) pipeline for the
#           aging text-mining project.
# Usage   : Edit `project_root` below, then run source("R_code/05_STM_FINAL.R")
# Outputs :
#   figures/   K_diagnostics.png
#              topic_prevalence_by_country_heatmap.png
#              topic_trends_by_year.png
#              doc_map_umap_tfidf.png
#              wordcloud_divergence_topics.png
#   tables/    K_diagnostics_table.csv  stm_parameter_table.csv
#              topic_terms.csv          methodology_figure_index.csv
#   validation/ classification_metrics.csv
#               confusion_matrix_nb.png  confusion_matrix_svm.png
#
# Author  : XIA Weihao
# =============================================================================
library(readxl)
options(stringsAsFactors = FALSE)
set.seed(2610)

# =============================================================================
# PATH CONFIG  <<< Edit ONLY these lines >>>
# =============================================================================
project_root <- "D:/Desktop/R_processing/Aging_Data"

raw_text_dir  <- file.path(project_root,
                           "Data_processed_advanced", "Text_Corpus")
metadata_path <- file.path(project_root,
                           "Data_processed_advanced", "country_ageing_data.csv")
out_fig_dir   <- file.path(project_root,
                           "Data_processed_advanced", "outputs", "figures")
out_tbl_dir   <- file.path(project_root,
                           "Data_processed_advanced", "outputs", "tables")
out_val_dir   <- file.path(project_root,
                           "Data_processed_advanced", "outputs", "validation")

# =============================================================================
# 1. INSTALL / LOAD PACKAGES
# =============================================================================
required_pkgs <- c(
  "readr", "dplyr", "stringr", "tibble", "purrr", "tidyr",
  "ggplot2", "scales", "ggtext", "showtext", "sysfonts",
  "stm", "textmineR",
  "tidytext", "quanteda",
  "caret", "e1071", "klaR", "yardstick",
  "uwot", "wordcloud", "RColorBrewer", "viridis",
  "patchwork", "ggrepel"
)

missing_pkgs <- required_pkgs[
  !vapply(required_pkgs, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_pkgs) > 0) {
  message("Installing missing packages: ", paste(missing_pkgs, collapse = ", "))
  install.packages(missing_pkgs, repos = "https://cloud.r-project.org")
}

suppressPackageStartupMessages({
  library(readr);    library(dplyr);   library(stringr); library(tibble)
  library(purrr);    library(tidyr);   library(ggplot2); library(scales)
  library(ggtext);   library(showtext)
  library(stm);      library(textmineR)
  library(tidytext); library(quanteda)
  library(caret);    library(e1071);   library(klaR);    library(yardstick)
  library(uwot);     library(wordcloud); library(RColorBrewer); library(viridis)
  library(patchwork); library(ggrepel)
})

showtext::showtext_auto()
showtext::showtext_opts(dpi = 300)

# =============================================================================
# 2. CREATE OUTPUT DIRECTORIES
# =============================================================================
for (d in c(out_fig_dir, out_tbl_dir, out_val_dir)) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

message("--- Paths ---")
message("raw_text_dir  : ", raw_text_dir)
message("metadata_path : ", metadata_path)
message("out_fig_dir   : ", out_fig_dir)

# =============================================================================
# 3. SHARED PLOT THEME
# =============================================================================
theme_stm <- function() {
  theme_bw(base_family = "sans", base_size = 14) +
    theme(
      plot.title    = element_text(face = "bold",  size = 18, colour = "black"),
      plot.subtitle = element_text(colour = "grey40", size = 13),
      plot.caption  = element_text(colour = "grey55", size = 11),
      panel.grid.minor  = element_blank(),
      plot.margin       = margin(16, 16, 16, 16)
    )
}

save_fig <- function(p, filename, width = 10, height = 6, dpi = 300) {
  ggsave(
    filename = file.path(out_fig_dir, filename),
    plot     = p,
    width    = width,
    height   = height,
    dpi      = dpi,
    bg       = "white"
  )
  message("Saved figure: ", filename)
}

# =============================================================================
# 4. READ & MATCH DOCUMENTS
# =============================================================================
if (!file.exists(metadata_path)) stop("Cannot find metadata CSV: ", metadata_path)
if (!dir.exists(raw_text_dir))   stop("Cannot find raw_text_dir: ", raw_text_dir)

# Read CSV metadata and normalise column names
meta_csv <- read_csv(metadata_path, show_col_types = FALSE) |>
  rename_with(~ str_squish(str_replace_all(., "\\s+", "_")))

# List only .txt files, excluding any full_corpus file
all_txt <- list.files(raw_text_dir, pattern = "\\.txt$",
                      full.names = TRUE, recursive = FALSE)
all_txt <- all_txt[!grepl("full_corpus", basename(all_txt))]
if (length(all_txt) == 0) stop("No .txt files found in: ", raw_text_dir)

# Manual mapping: CSV Country value -> actual corpus filename
country_file_map <- c(
  "America"                    = "corpus_America.txt",
  "America and Canada"         = "corpus_America.txt",
  "China"                      = "corpus_China_Koreas.txt",
  "North and South Korea"      = "corpus_China_Koreas.txt",
  "Italy and Southern Europe"  = "corpus_Europe_Coutries.txt",
  "Nordic Countries"           = "corpus_Europe_Coutries.txt",
  "Russia and Eastern Europe"  = "corpus_Europe_Coutries.txt",
  "Germany"                    = "corpus_Germany.txt",
  "Japan"                      = "corpus_Japan.txt",
  "West Africa"                = "corpus_Westafrica_LatinAmerica_Arab.txt",
  "Mexico and Latin America"   = "corpus_Westafrica_LatinAmerica_Arab.txt",
  "Arab_Counries"              = "corpus_Westafrica_LatinAmerica_Arab.txt"
)

# Build full path lookup
country_path_map <- setNames(
  file.path(raw_text_dir, country_file_map),
  names(country_file_map)
)

# Add matched_path column via lookup
meta_csv$matched_path <- country_path_map[str_squish(as.character(meta_csv$Country))]

# Report any unmatched Country values
unmatched <- meta_csv[is.na(meta_csv$matched_path), ]
if (nrow(unmatched) > 0) {
  message("WARNING: unmatched Country values (skipped):")
  for (v in unique(unmatched$Country)) message("  ", v)
}

# Keep matched rows and deduplicate by corpus file
docs_meta <- meta_csv[!is.na(meta_csv$matched_path), ]
docs_meta <- docs_meta[!duplicated(docs_meta$matched_path), ]
docs_meta <- data.frame(
  matched_path = docs_meta$matched_path,
  country      = str_squish(as.character(docs_meta$Country)),
  year         = as.integer(docs_meta$Year),
  stringsAsFactors = FALSE
)
docs_meta <- docs_meta[order(docs_meta$matched_path), ]

n_docs <- nrow(docs_meta)
message("Matched documents: ", n_docs)

if (n_docs < 5) {
  stop("Fewer than 5 documents matched. Found ", n_docs, ".")
}

# Read each corpus file as a single string
read_utf8 <- function(path) {
  paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = " ")
}

docs_text <- vapply(docs_meta$matched_path, read_utf8, character(1))

message("Documents loaded: ", n_docs, " | Countries: ",
        length(unique(docs_meta$country)))

# =============================================================================
# 5. STM PREPROCESSING
# =============================================================================
message("--- Running textProcessor ---")

processed <- textProcessor(
  documents          = docs_text,
  metadata           = docs_meta,
  lowercase          = TRUE,
  removestopwords    = TRUE,
  removenumbers      = TRUE,
  removepunctuation  = TRUE,
  wordLengths        = c(3, Inf),
  stem               = FALSE,
  verbose            = FALSE
)

prep <- prepDocuments(
  processed$documents,
  processed$vocab,
  processed$meta,
  lower.thresh = 3,
  verbose      = FALSE
)

documents  <- prep$documents
vocab      <- prep$vocab
meta_stm   <- prep$meta

message("After prepDocuments: ", length(documents), " docs, ",
        length(vocab), " vocab terms")

if (length(documents) < 3) {
  stop("Too few documents after preprocessing (", length(documents),
       "). Cannot fit STM. Check your txt files.")
}

# =============================================================================
# 6. K SELECTION
# =============================================================================
K_candidates <- 5:15
# K must be strictly less than the number of documents
K_candidates <- K_candidates[K_candidates < length(documents)]
if (length(K_candidates) == 0) {
  K_candidates <- seq(2, length(documents) - 1)
}
# Require K >= 3 to avoid degenerate models
K_candidates <- K_candidates[K_candidates >= 3]
if (length(K_candidates) == 0) {
  stop("Cannot run K selection: document count too small (", length(documents), ").")
}

message("Fitting STM for K in: ", paste(K_candidates, collapse = ", "))

fits <- list()
for (K in K_candidates) {
  message("  Fitting K = ", K, " ...")
  fits[[as.character(K)]] <- stm(
    documents  = documents,
    vocab      = vocab,
    K          = K,
    prevalence = ~ country + year,
    data       = meta_stm,
    init.type  = "Spectral",
    max.em.its = 75,
    verbose    = FALSE
  )
}

# Use semanticCoherence() and exclusivity() instead of topicQuality()
# because topicQuality() only prints results and returns NULL
diag_tbl <- map_dfr(K_candidates, function(K) {
  mod <- fits[[as.character(K)]]
  
  coherence_vals   <- semanticCoherence(model = mod, documents = documents)
  exclusivity_vals <- exclusivity(mod)
  
  tibble(
    K                = K,
    mean_coherence   = mean(coherence_vals,   na.rm = TRUE),
    mean_exclusivity = mean(exclusivity_vals, na.rm = TRUE)
  )
}) |>
  mutate(score = {
    sc <- scale(mean_coherence)[, 1]
    se <- scale(mean_exclusivity)[, 1]
    ifelse(is.nan(sc), 0, sc) + ifelse(is.nan(se), 0, se)
  }) |>
  arrange(desc(score))

best_K <- diag_tbl$K[1]
message("Selected K = ", best_K)

write_csv(diag_tbl, file.path(out_tbl_dir, "K_diagnostics_table.csv"))

# =============================================================================
# 7. FIGURE 1 -> K Diagnostics
# =============================================================================
diag_long <- diag_tbl |>
  pivot_longer(c(mean_coherence, mean_exclusivity),
               names_to = "metric", values_to = "value") |>
  mutate(metric = recode(metric,
                         mean_coherence   = "Coherence",
                         mean_exclusivity = "Exclusivity"))

p_diag <- ggplot(diag_long, aes(x = K, y = value, colour = metric)) +
  annotate("rect",
           xmin = best_K - 0.4, xmax = best_K + 0.4,
           ymin = -Inf, ymax = Inf,
           fill = "yellow", alpha = 0.35) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2.5) +
  geom_vline(xintercept = best_K, linetype = "dashed",
             colour = "red", linewidth = 0.9) +
  annotate("label",
           x = best_K, y = max(diag_long$value, na.rm = TRUE),
           label = paste0("K = ", best_K),
           colour = "red", fill = "white", size = 4.5, fontface = "bold",
           vjust = 1.2) +
  scale_colour_manual(values = c(Coherence = "#1565C0", Exclusivity = "#E65100")) +
  scale_x_continuous(breaks = K_candidates) +
  labs(
    title    = "STM Topic Number Diagnostics",
    subtitle = paste0("Selected K = ", best_K,
                      "  (max combined scaled score)"),
    caption  = "Higher coherence = more interpretable; Higher exclusivity = more distinctive",
    x = "Number of Topics (K)",
    y = "Mean Metric Value",
    colour = "Metric"
  ) +
  theme_stm()

save_fig(p_diag, "K_diagnostics.png", width = 10, height = 6)

# =============================================================================
# 8. FINAL STM MODEL
# =============================================================================
final_stm <- fits[[as.character(best_K)]]

theta           <- final_stm$theta
colnames(theta) <- paste0("topic_", seq_len(ncol(theta)))

# Bind topic proportions with metadata using $ extraction to avoid
# dplyr::select() namespace conflicts
theta_df <- as_tibble(theta) |>
  mutate(doc_index = row_number()) |>
  bind_cols(
    data.frame(
      matched_path = meta_stm$matched_path,
      country      = meta_stm$country,
      year         = meta_stm$year,
      stringsAsFactors = FALSE
    )
  )

# Write STM parameter summary table
param_tbl <- tibble(
  Parameter      = c("D", "V", "K", "prevalence_formula",
                     "random_seed", "lower_thresh", "stem"),
  Value          = c(length(documents), length(vocab), best_K,
                     "~ country + year", 2610, 3, "FALSE"),
  Interpretation = c(
    "Number of documents used in STM",
    "Vocabulary size after preprocessing",
    "Number of latent topics (coherence + exclusivity optimised)",
    "Covariates explaining topic prevalence",
    "Random seed for reproducibility",
    "Min term frequency in prepDocuments()",
    "Stemming disabled"
  )
)
write_csv(param_tbl, file.path(out_tbl_dir, "stm_parameter_table.csv"))

# Write top-term table (prob and FREX)
lab <- labelTopics(final_stm, n = 12)
topic_terms_tbl <- tibble(
  Topic    = seq_len(best_K),
  Top_Prob = apply(lab$prob, 1, paste, collapse = ", "),
  Top_FREX = apply(lab$frex, 1, paste, collapse = ", ")
)
write_csv(topic_terms_tbl, file.path(out_tbl_dir, "topic_terms.csv"))

# =============================================================================
# 9. FIGURE 2 -> Topic Prevalence by Country Heatmap
# =============================================================================
# Extract topic column names once to avoid repeated grep() calls
topic_cols <- grep("^topic_", colnames(theta_df), value = TRUE)
theta_sub  <- theta_df[, c("country", topic_cols)]

theta_long <- theta_sub |>
  pivot_longer(cols      = all_of(topic_cols),
               names_to  = "topic",
               values_to = "theta") |>
  group_by(country, topic) |>
  summarise(mean_theta = mean(theta, na.rm = TRUE), .groups = "drop")

# Order topics by descending global mean prevalence
topic_order <- theta_long |>
  group_by(topic) |>
  summarise(gm = mean(mean_theta, na.rm = TRUE), .groups = "drop") |>
  arrange(desc(gm)) |>
  pull(topic)

theta_long <- theta_long |>
  mutate(topic = factor(topic, levels = topic_order))

p_heat <- ggplot(theta_long, aes(x = topic, y = country, fill = mean_theta)) +
  geom_tile(colour = "white", linewidth = 0.3) +
  geom_text(
    aes(
      label  = sprintf("%.2f", mean_theta),
      colour = ifelse(mean_theta > 0.15, "white", "grey20")
    ),
    size = 3.2, fontface = "bold"
  ) +
  scale_fill_viridis_c(option = "plasma",
                       labels = percent_format(accuracy = 0.1)) +
  scale_colour_identity() +
  labs(
    title    = "Topic Prevalence by Country / Region",
    subtitle = paste0("STM K = ", best_K,
                      "  |  mean document-topic proportion (theta)"),
    caption  = "Each row = regional corpus; each column = latent STM topic",
    x = "Topic", y = NULL, fill = "Mean theta"
  ) +
  theme_stm() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

save_fig(p_heat, "topic_prevalence_by_country_heatmap.png", width = 12, height = 7)

# =============================================================================
# 10. FIGURE 3 -> Topic Trends by Year
# =============================================================================
# Use base-R subsetting to avoid dplyr::select() conflicts
year_topic_cols <- grep("^topic_", colnames(theta_df), value = TRUE)
theta_year_sub  <- theta_df[, c("year", year_topic_cols)]

theta_year <- theta_year_sub |>
  pivot_longer(cols      = all_of(year_topic_cols),
               names_to  = "topic",
               values_to = "theta") |>
  group_by(year, topic) |>
  summarise(mean_theta = mean(theta, na.rm = TRUE), .groups = "drop")

p_trend <- ggplot(theta_year,
                  aes(x = year, y = mean_theta,
                      colour = topic, group = topic)) +
  geom_line(linewidth = 0.9, alpha = 0.85) +
  geom_point(size = 2.2) +
  scale_colour_viridis_d(option = "turbo") +
  scale_y_continuous(labels = percent_format(accuracy = 0.1)) +
  scale_x_continuous(breaks = pretty(theta_year$year)) +
  labs(
    title    = "Topic Prevalence Trends Over Time",
    subtitle = paste0("STM K = ", best_K, "  |  mean theta per year"),
    caption  = "Trends reflect changes in aging discourse emphasis",
    x = "Year", y = "Mean Topic Proportion", colour = "Topic"
  ) +
  theme_stm()

save_fig(p_trend, "topic_trends_by_year.png", width = 11, height = 6)

# =============================================================================
# 11. FIGURE 4 -> UMAP Document Map
# =============================================================================
message("--- Building TF-IDF matrix for UMAP ---")

corp_q <- quanteda::corpus(docs_text)
tok_q  <- quanteda::tokens(corp_q,
                           remove_punct   = TRUE,
                           remove_numbers = TRUE) |>
  quanteda::tokens_remove(quanteda::stopwords("en"))

dfm_q     <- quanteda::dfm(tok_q)
dfm_q     <- quanteda::dfm_trim(dfm_q, min_termfreq = 2)
dfm_tfidf <- quanteda::dfm_tfidf(dfm_q)
X         <- as.matrix(dfm_tfidf)

# PCA to 50 components first: reduces noise and speeds up UMAP.
# 50 is a practical upper bound that retains most TF-IDF variance
# while staying within UMAP's recommended input dimensionality range.
n_comp  <- min(50, ncol(X), nrow(X) - 1)
pca_fit <- prcomp(X, center = TRUE, scale. = FALSE)
X_pca50 <- pca_fit$x[, seq_len(n_comp), drop = FALSE]

# n_neighbors clamped to (n_docs - 1) for small corpora
n_neighbors_umap <- min(10, nrow(X) - 1)
set.seed(2610)
umap_xy <- uwot::umap(
  X_pca50,
  n_neighbors = n_neighbors_umap,
  min_dist    = 0.3,
  metric      = "cosine"
)

umap_df <- tibble(
  UMAP1   = umap_xy[, 1],
  UMAP2   = umap_xy[, 2],
  country = meta_stm$country,
  year    = meta_stm$year
)

p_umap <- ggplot(umap_df, aes(x = UMAP1, y = UMAP2, colour = country)) +
  geom_point(size = 4, alpha = 0.9) +
  ggrepel::geom_label_repel(
    aes(label = paste0(country, "\n(", year, ")")),
    fontface       = "bold",
    fill           = "white",
    segment.colour = "grey50",
    size           = 3.2,
    max.overlaps   = 20,
    show.legend    = FALSE
  ) +
  scale_colour_viridis_d(option = "turbo") +
  labs(
    title    = "Document Map: UMAP Projection of TF-IDF",
    subtitle = paste0("n = ", nrow(umap_df), " documents  |  ",
                      "PCA(", n_comp, ") -> UMAP(cosine)"),
    caption  = "PCA(50) -> UMAP(cosine); points = documents",
    x = "UMAP-1", y = "UMAP-2"
  ) +
  theme_stm() +
  theme(legend.position = "none")

save_fig(p_umap, "doc_map_umap_tfidf.png", width = 11, height = 7)

# =============================================================================
# 12. FIGURE 5 -> Divergence Word Cloud
# =============================================================================
message("--- Building divergence word cloud ---")

theta_mat           <- as.matrix(final_stm$theta)
colnames(theta_mat) <- paste0("topic_", seq_len(ncol(theta_mat)))

# Use base-R subsetting throughout to avoid dplyr::select() conflicts
wc_topic_cols        <- grep("^topic_", colnames(theta_mat), value = TRUE)
theta_mat_df         <- as.data.frame(theta_mat)
theta_mat_df$country <- meta_stm$country

# Compute mean topic proportion per country region
theta_by_country <- theta_mat_df |>
  group_by(country) |>
  summarise(across(all_of(wc_topic_cols), \(x) mean(x, na.rm = TRUE)),
            .groups = "drop")

# Compute cross-region variance for each topic using vapply (no select needed)
topic_only <- theta_by_country[, wc_topic_cols]
topic_var  <- data.frame(
  topic              = wc_topic_cols,
  var_across_regions = vapply(topic_only, var, numeric(1), na.rm = TRUE),
  stringsAsFactors   = FALSE
) |>
  arrange(desc(var_across_regions))

# Select top-3 highest-variance topics as divergent topics
n_pick_div     <- min(3, nrow(topic_var))
diverge_topics <- topic_var$topic[seq_len(n_pick_div)]

# Extract beta: stm stores log-probabilities as beta$logbeta[[1]] (K x V matrix)
# exp() converts log-probabilities to word probabilities
beta_mat           <- exp(final_stm$beta$logbeta[[1]])
rownames(beta_mat) <- paste0("topic_", seq_len(nrow(beta_mat)))

# Build word weight vector by averaging beta rows for divergent topics
make_word_weights <- function(topic_names) {
  idx <- as.integer(str_remove(topic_names, "topic_"))
  w   <- colMeans(beta_mat[idx, , drop = FALSE])
  names(w) <- vocab
  sort(w, decreasing = TRUE)
}

div_weights <- make_word_weights(diverge_topics)

# Filter out non-finite or zero weights before passing to wordcloud
div_weights_clean <- div_weights[seq_len(min(120, length(div_weights)))]
div_weights_clean <- div_weights_clean[
  is.finite(div_weights_clean) & div_weights_clean > 0
]

if (length(div_weights_clean) == 0) {
  message("WARNING: No valid word weights for wordcloud, skipping.")
} else {
  wc_path <- file.path(out_fig_dir, "wordcloud_divergence_topics.png")
  png(wc_path, width = 3000, height = 2000, res = 200, bg = "#FFF8F0")
  par(mar = c(2, 2, 3, 2))
  tryCatch({
    wordcloud::wordcloud(
      words          = names(div_weights_clean),
      freq           = div_weights_clean,
      random.order   = FALSE,
      rot.per        = 0.2,
      scale          = c(3, 0.4),
      colors         = colorRampPalette(c("#B71C1C", "#EF5350", "#FFAB91"))(8),
      ordered.colors = FALSE
    )
    title(
      main     = "Divergent Aging Discourse: Region-Specific Topics",
      sub      = "High cross-region variance topics - words most distinctive to specific regions",
      cex.main = 1.2, font.main = 2, col.main = "#B71C1C",
      cex.sub  = 0.9, col.sub  = "#666666"
    )
  }, error = function(e) {
    message("WARNING: wordcloud failed: ", e$message)
  })
  dev.off()
  message("Saved figure: wordcloud_divergence_topics.png")
}

# =============================================================================
# 13. TABLES -> methodology_figure_index.csv
# =============================================================================
fig_index <- tibble(
  Figure_File   = c(
    "K_diagnostics.png",
    "topic_prevalence_by_country_heatmap.png",
    "topic_trends_by_year.png",
    "doc_map_umap_tfidf.png",
    "wordcloud_divergence_topics.png"
  ),
  Output_Folder = rep(out_fig_dir, 5),
  Purpose_in_Methodology = c(
    "Methodology: K selection diagnostics (coherence and exclusivity trade-off)",
    "Methodology: Cross-region structural comparison via topic prevalence heatmap",
    "Results: Temporal evolution of topic prevalence over publication years",
    "Results: 2D narrative similarity map via UMAP on TF-IDF features",
    "Results/Discussion: Divergent region-specific aging discourse word cloud"
  )
)
write_csv(fig_index, file.path(out_tbl_dir, "methodology_figure_index.csv"))
message("Saved table: methodology_figure_index.csv")

# =============================================================================
# 14. VALIDATION -> TF-IDF classification (NaiveBayes + LinearSVM)
# =============================================================================
message("--- Running classification validation (features: TF-IDF matrix X) ---")

y <- factor(meta_stm$country)

# Remove columns where ANY class has zero or NA within-class variance
# klaR::NaiveBayes() checks per-class variance and fails on NA comparisons
class_var_ok <- vapply(seq_len(ncol(X)), function(j) {
  col <- X[, j]
  all(vapply(levels(y), function(lv) {
    vals <- col[y == lv]
    v <- var(vals, na.rm = TRUE)
    !is.na(v) && v > 0
  }, logical(1)))
}, logical(1))

X <- X[, class_var_ok, drop = FALSE]
message("Feature matrix after per-class variance filter: ",
        nrow(X), " docs x ", ncol(X), " terms")

use_loo <- length(y) <= 20

if (use_loo) {
  message("LOO cross-validation (n = ", length(y), " docs)")
  nb_preds  <- character(length(y))
  svm_preds <- character(length(y))
  
  for (i in seq_along(y)) {
    x_tr <- X[-i, , drop = FALSE]
    y_tr <- droplevels(y[-i])
    # Bind test row into a 1-row data.frame to avoid klaR subscript bug
    x_te <- X[i, , drop = FALSE]
    x_te_df <- as.data.frame(x_te)
    
    # Remove any columns that become zero-variance within this fold's training set
    fold_vars <- apply(x_tr, 2, var, na.rm = TRUE)
    keep_cols <- !is.na(fold_vars) & fold_vars > 0
    x_tr_fold    <- x_tr[, keep_cols, drop = FALSE]
    x_te_fold_df <- x_te_df[, keep_cols, drop = FALSE]
    
    # Skip fold if too few features remain
    if (ncol(x_tr_fold) == 0) {
      nb_preds[i]  <- NA_character_
      svm_preds[i] <- NA_character_
      next
    }
    
    # Naive Bayes
    tryCatch({
      nb_m        <- klaR::NaiveBayes(x = x_tr_fold, grouping = y_tr,
                                      usekernel = FALSE)
      nb_preds[i] <- as.character(predict(nb_m, x_te_fold_df)$class)
    }, error = function(e) {
      nb_preds[i] <<- NA_character_
    })
    
    # Linear SVM
    tryCatch({
      svm_m         <- e1071::svm(x = x_tr_fold, y = y_tr,
                                  kernel = "linear", cost = 1, scale = FALSE)
      svm_preds[i]  <- as.character(predict(svm_m, x_te_fold_df))
    }, error = function(e) {
      svm_preds[i] <<- NA_character_
    })
  }
  
  nb_pred  <- factor(nb_preds,  levels = levels(y))
  svm_pred <- factor(svm_preds, levels = levels(y))
  y_test   <- y
    

} else {
  set.seed(2610)
  idx_tr  <- caret::createDataPartition(y, p = 0.8, list = FALSE)
  x_train <- X[ idx_tr, , drop = FALSE]
  x_test  <- X[-idx_tr, , drop = FALSE]
  y_train <- y[ idx_tr]
  y_test  <- y[-idx_tr]
  
  nb_model  <- klaR::NaiveBayes(x = x_train, grouping = y_train,
                                usekernel = FALSE)
  nb_pred   <- predict(nb_model, x_test)$class
  
  svm_model <- e1071::svm(x = x_train, y = y_train, kernel = "linear",
                          cost = 1, scale = FALSE)
  svm_pred  <- predict(svm_model, x_test)
}

# Macro-averaged F1 score for both classifiers
f1_nb  <- yardstick::f_meas_vec(truth = y_test, estimate = nb_pred,
                                estimator = "macro")
f1_svm <- yardstick::f_meas_vec(truth = y_test, estimate = svm_pred,
                                estimator = "macro")

metrics_tbl <- tibble(
  Model    = c("NaiveBayes_TFIDF", "LinearSVM_TFIDF"),
  Macro_F1 = c(f1_nb, f1_svm),
  Strategy = ifelse(use_loo, "LOO", "80/20 split"),
  n_docs   = length(y)
)
write_csv(metrics_tbl, file.path(out_val_dir, "classification_metrics.csv"))
message("Saved: classification_metrics.csv")

# Confusion matrix helper using viridis mako palette
plot_cm <- function(truth, pred, title_str) {
  cm_df <- as.data.frame(table(truth = truth, pred = pred))
  ggplot(cm_df, aes(x = pred, y = truth, fill = Freq)) +
    geom_tile(colour = "white", linewidth = 0.4) +
    geom_text(aes(label = Freq), size = 3.5) +
    scale_fill_viridis_c(option = "mako") +
    labs(title = title_str, x = "Predicted", y = "True", fill = "Count") +
    theme_stm() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1),
          legend.position = "right")
}

ggsave(
  file.path(out_val_dir, "confusion_matrix_nb.png"),
  plot   = plot_cm(y_test, nb_pred,
                   "Confusion Matrix: Naive Bayes (TF-IDF)"),
  width  = 9, height = 7, dpi = 300, bg = "white"
)
ggsave(
  file.path(out_val_dir, "confusion_matrix_svm.png"),
  plot   = plot_cm(y_test, svm_pred,
                   "Confusion Matrix: Linear SVM (TF-IDF)"),
  width  = 9, height = 7, dpi = 300, bg = "white"
)
message("Saved: confusion_matrix_nb.png  confusion_matrix_svm.png")

# =============================================================================
# 15. DONE
# =============================================================================
message("\n=== All outputs complete ===")
message("Figures   : ", out_fig_dir)
message("Tables    : ", out_tbl_dir)
message("Validation: ", out_val_dir)
message("Selected K = ", best_K, "  |  Documents = ", length(documents),
        "  |  Vocab = ", length(vocab))