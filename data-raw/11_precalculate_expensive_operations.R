###########################################################
## PRE-CALCULATE EXPENSIVE OPERATIONS FOR APP PERFORMANCE ##
###########################################################

library(dplyr)
library(tidytext)
library(widyr)
library(tibble)

# Load data
df_bydefinition <- read.csv("data/df_bydefinition.csv", stringsAsFactors = FALSE)
df_byterm <- read.csv("data/df_byterm.csv", stringsAsFactors = FALSE)

cat("Pre-calculating expensive operations...\n")

####################################
## 1. PRE-CALCULATE TERM PAIRS
####################################
cat("  1. Calculating term pair co-occurrences...\n")

term_words <- df_bydefinition %>%
  group_by(term) %>%
  summarise(words = list(unique(unlist(strsplit(def_clean, "\\s+")))), .groups = "drop")

term_pairs <- expand.grid(term_words$term, term_words$term, stringsAsFactors = FALSE)
colnames(term_pairs) <- c("from", "to")
term_pairs <- term_pairs[term_pairs$from != term_pairs$to, ]

term_pairs <- term_pairs %>%
  rowwise() %>%
  mutate(pair_id = paste(sort(c(from, to)), collapse = "_")) %>%
  distinct(pair_id, .keep_all = TRUE) %>%
  ungroup() %>%
  select(-pair_id)

term_pairs$weight <- mapply(function(x, y) {
  length(intersect(
    term_words$words[[which(term_words$term == x)]],
    term_words$words[[which(term_words$term == y)]]
  ))
}, term_pairs$from, term_pairs$to)

# Save pre-calculated term pairs
write.csv(term_pairs, "data/term_pairs_precalculated.csv", row.names = FALSE)
cat("    Saved:", nrow(term_pairs), "term pairs\n")

####################################
## 2. PRE-CALCULATE WORD TOKENS FOR EACH CONCEPT
####################################
cat("  2. Pre-tokenizing definitions by concept...\n")

# For word-level analysis
concept_tokens_list <- list()

unique_concepts <- unique(df_bydefinition$concept)

for(concept in unique_concepts) {
  defs <- df_bydefinition %>%
    filter(concept == !!concept) %>%
    mutate(def_clean = trimws(as.character(def_clean))) %>%
    filter(!is.na(def_clean) & nzchar(def_clean)) %>%
    transmute(def_id = def_ID, text = def_clean)
  
  if(nrow(defs) > 0) {
    tokens <- tibble::tibble(def_id = defs$def_id, text = defs$text) %>%
      tidytext::unnest_tokens(word, text)
    
    if(nrow(tokens) > 0) {
      # Calculate word frequencies
      if(n_distinct(defs$def_id) == 1) {
        word_data <- tokens %>%
          count(word, sort = TRUE) %>%
          slice_head(n = 50)  # Top 50 words
        
        concept_tokens_list[[concept]] <- list(
          type = "frequency",
          data = word_data
        )
      } else {
        # Calculate co-occurrence
        cooc_data <- tokens %>%
          widyr::pairwise_count(word, def_id, sort = TRUE)
        
        concept_tokens_list[[concept]] <- list(
          type = "cooccurrence",
          data = cooc_data
        )
      }
    }
  }
}

# Save as RDS for efficiency
saveRDS(concept_tokens_list, "data/concept_tokens_precalculated.rds")
cat("    Saved word data for", length(concept_tokens_list), "concepts\n")

####################################
## 3. PRE-JOIN DEFINITION EDGES DATA
####################################
cat("  3. Pre-joining definition network edges data...\n")

# Load pairwise similarity
pairwise_cosine_similarity <- read.csv("data/pairwise_cosine_similarity.csv", stringsAsFactors = FALSE)

# Pre-join with definition data to avoid expensive joins in the app
definition_edges_prejoin <- pairwise_cosine_similarity %>%
  filter(!is.na(cosine_similarity)) %>%
  left_join(
    df_bydefinition %>% select(def_ID, term, source, definition, cluster_name),
    by = c("def_ID1" = "def_ID")
  ) %>%
  rename(term1 = term, source1 = source, def1 = definition, cluster1 = cluster_name) %>%
  left_join(
    df_bydefinition %>% select(def_ID, term, source, definition, cluster_name),
    by = c("def_ID2" = "def_ID")
  ) %>%
  rename(term2 = term, source2 = source, def2 = definition, cluster2 = cluster_name)

saveRDS(definition_edges_prejoin, "data/definition_edges_prejoin.rds")
cat("    Saved", nrow(definition_edges_prejoin), "pre-joined edges\n")

####################################
## 4. PRE-CALCULATE CLUSTER DROPDOWN CHOICES
####################################
cat("  4. Pre-calculating dropdown choices...\n")

cluster_terms <- df_byterm %>%
  filter(!is.na(cluster_name), cluster_name != "", !is.na(term), term != "") %>%
  group_by(cluster_name) %>%
  summarise(terms = list(sort(unique(as.character(term)))), .groups = "drop")

saveRDS(cluster_terms, "data/cluster_terms_lookup.rds")
cat("    Saved", nrow(cluster_terms), "clusters\n")

cat("\nPre-calculation complete!\n")
cat("Run this script whenever you update the source data.\n")
