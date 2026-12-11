##ECON 370: TEXT AS DATA PROJECT
## Fake vs. Real News

# PRELIMINARIES ================================================================

library(tidyverse)
library(tidytext)
library(tm)
library(lubridate)

# Reset the graphics device before creating plots.
graphics.off()

setwd("~/Downloads/archive-2 2")

# LOAD DATA ====================================================================

Fake_news <- read_csv("Fake.csv")
True_news <- read_csv("True.csv")

Fake_news$is_fake <- 1
True_news$is_fake <- 0

News <- bind_rows(Fake_news, True_news)

# Create useful variables
News <- News %>%
  mutate(
    id = row_number(),                                # unique article id
    type = if_else(is_fake == 1, "Fake", "Real"),    # readable label
    date = mdy(date, quiet = TRUE),                  # convert date
    year = year(date)
  )

table(News$type)
summary(News)

# NEW: Check whether the two samples cover comparable dates and lengths.
# Lengths are word counts before removing stopwords.
News %>%
  count(type, year) %>%
  pivot_wider(names_from = type, values_from = n, values_fill = 0) %>%
  arrange(year) %>%
  print(n = Inf)

News %>%
  filter(year %in% c(2016, 2017)) %>%
  mutate(month = floor_date(date, "month")) %>%
  count(month, type) %>%
  pivot_wider(names_from = type, values_from = n, values_fill = 0) %>%
  print(n = Inf)

# Keep the full data for the historical election graph only.
News_all <- News

# Use the comparable calendar years for all other analyses.
News <- News %>% filter(year %in% c(2016, 2017))

# Descriptive statistics for the main sample.
News %>%
  group_by(type) %>%
  summarise(articles = n(),
            mean_headline_words = mean(str_count(title, "\\S+"), na.rm = TRUE),
            mean_article_words = mean(str_count(text, "\\S+"), na.rm = TRUE),
            .groups = "drop") %>%
  print()

# STOPWORDS ====================================================================

stopwords <- tibble(word = tm::stopwords())

# TOKENIZE TITLES AND REMOVE STOPWORDS =========================================

# Turn each title into individual words, keep only real words,
# and remove common stopwords like "the", "and", etc.

news_words <- News %>%
  select(id, type, year, title) %>%
  unnest_tokens(word, title) %>%
  filter(str_detect(word, "[a-zA-Z]")) %>%
  anti_join(stopwords, by = "word")

# ------------------------------------------------------------------------------
# PART 1: MOST COMMON WORDS
# ------------------------------------------------------------------------------

# Count words within fake and real news
word_counts <- news_words %>%
  count(type, word, sort = TRUE)

# Convert counts into term frequency (proportion)
word_freq <- word_counts %>%
  group_by(type) %>%
  mutate(tf = n / sum(n)) %>%
  ungroup()

# Top 12 words for each group
top_words <- word_freq %>%
  group_by(type) %>%
  slice_max(tf, n = 12, with_ties = FALSE) %>%
  ungroup()

# Table
top_words

# NEW: Compare frequencies across ALL words, not only the most common.
# Zero means the word was absent in one of the two observed groups.
word_diff <- word_freq %>%
  select(type, word, tf) %>%
  pivot_wider(names_from = type, values_from = tf, values_fill = 0) %>%
  mutate(difference = Fake - Real)

# Show the six strongest differences in each direction.
word_diff_top <- bind_rows(
  word_diff %>% filter(difference < 0) %>% slice_min(difference, n = 6, with_ties = FALSE),
  word_diff %>% filter(difference > 0) %>% slice_max(difference, n = 6, with_ties = FALSE)
)
print(word_diff_top, n = 12)

# Most common words in Fake and Real news.
print(ggplot(top_words,
             aes(x = reorder_within(word, tf, type), y = tf, fill = type)) +
        geom_col(show.legend = FALSE) +
        facet_wrap(~type, scales = "free_y", nrow = 1) +
        scale_x_reordered() +
        scale_fill_manual(values = c("Fake" = "#F8766D", "Real" = "#00BFC4")) +
        coord_flip() +
        labs(title = "Most Common Words in Fake vs. Real News",
             x = NULL, y = "Term Frequency") +
        theme_minimal() +
        theme(axis.text.y = element_text(face = "bold")))

# Separate figure: words with the largest Fake - Real differences.
word_plot <- word_diff_top %>%
  mutate(type = if_else(difference > 0, "Fake", "Real"))

print(ggplot(word_plot,
             aes(x = reorder(word, difference), y = difference, fill = type)) +
        geom_col() +
        geom_hline(yintercept = 0, color = "gray60") +
        scale_fill_manual(values = c("Fake" = "#F8766D", "Real" = "#00BFC4"),
                          labels = c("Fake" = "More common in Fake", "Real" = "More common in Real")) +
        coord_flip() +
        labs(title = "Most Distinguishing Words: Fake - Real",
             x = NULL, y = "Difference in Term Frequency", fill = NULL) +
        theme_minimal() +
        theme(axis.text.y = element_text(face = "bold")) +
        theme(legend.position = "bottom"))

#### extra for two word tokenizing 

# step: most common two-word phrases (bigrams) ---------------------------------

# Tokenize headlines into pairs of consecutive words
# instead of individual words.

news_bigrams <- News %>%
  select(type, title) %>%
  unnest_tokens(bigram, title, token = "ngrams", n = 2)

# Separate the two words so we can remove stopwords.
# This removes phrases such as "in the" or "and the".

news_bigrams <- news_bigrams %>%
  separate(bigram, into = c("word1", "word2"), sep = " ") %>%
  filter(!word1 %in% stopwords$word,
         !word2 %in% stopwords$word,
         str_detect(word1, "[a-zA-Z]"),
         str_detect(word2, "[a-zA-Z]")) %>%
  unite(bigram, word1, word2, sep = " ")

# Count bigrams and calculate their term frequencies
# separately for fake and real news.

bigram_freq <- news_bigrams %>%
  count(type, bigram) %>%
  group_by(type) %>%
  mutate(tf = n / sum(n)) %>%
  ungroup()

# Select the 8 most common bigrams in each news type.

top_bigrams <- bigram_freq %>%
  group_by(type) %>%
  slice_max(tf, n = 8, with_ties = FALSE) %>%
  ungroup()

# Table
print(top_bigrams, n = 16)

# NEW: Difference in bigram frequencies (Fake minus Real).
bigram_diff <- bigram_freq %>%
  select(type, bigram, tf) %>%
  pivot_wider(names_from = type, values_from = tf, values_fill = 0) %>%
  mutate(difference = Fake - Real)

bigram_diff_top <- bind_rows(
  bigram_diff %>% filter(difference < 0) %>% slice_min(difference, n = 4, with_ties = FALSE),
  bigram_diff %>% filter(difference > 0) %>% slice_max(difference, n = 4, with_ties = FALSE)
)
print(bigram_diff_top, n = 8)

# Most common bigrams in Fake and Real news.
print(ggplot(top_bigrams,
             aes(x = reorder_within(bigram, tf, type), y = tf, fill = type)) +
        geom_col(show.legend = FALSE) +
        facet_wrap(~type, scales = "free_y", nrow = 1) +
        scale_x_reordered() +
        scale_fill_manual(values = c("Fake" = "#F8766D", "Real" = "#00BFC4")) +
        coord_flip() +
        labs(title = "Most Common Bigrams in Fake vs. Real News",
             x = NULL, y = "Bigram Frequency") +
        theme_minimal() +
        theme(axis.text.y = element_text(face = "bold")))

# Separate figure: bigrams with the largest Fake - Real differences.
bigram_plot <- bigram_diff_top %>%
  mutate(type = if_else(difference > 0, "Fake", "Real"))

print(ggplot(bigram_plot,
             aes(x = reorder(bigram, difference), y = difference, fill = type)) +
        geom_col() +
        geom_hline(yintercept = 0, color = "gray60") +
        scale_fill_manual(values = c("Fake" = "#F8766D", "Real" = "#00BFC4"),
                          labels = c("Fake" = "More common in Fake", "Real" = "More common in Real")) +
        coord_flip() +
        labs(title = "Most Distinguishing Bigrams: Fake - Real",
             x = NULL, y = "Difference in Bigram Frequency", fill = NULL) +
        theme_minimal() +
        theme(axis.text.y = element_text(face = "bold")) +
        theme(legend.position = "bottom"))

# ------------------------------------------------------------------------------
# PART 2: ELECTION ANALYSIS
# ------------------------------------------------------------------------------

# We use:
# Before election = 2015
# During election = 2016
# After election = 2017

# Retain 2015 for historical context, even if only fake news is available.
election_words <- News_all %>%
  filter(year %in% c(2015, 2016, 2017)) %>%
  select(id, type, year, title) %>%
  unnest_tokens(word, title) %>%
  filter(str_detect(word, "[a-zA-Z]")) %>%
  anti_join(stopwords, by = "word") %>%
  mutate(
    period = case_when(
      year == 2015 ~ "Before Election",
      year == 2016 ~ "During Election",
      year == 2017 ~ "After Election"
    ),
    period = factor(period,
                    levels = c("Before Election",
                               "During Election",
                               "After Election")),
    type = factor(type, levels = c("Fake", "Real"))
  )

# Count words and calculate term frequency within each type-period group
election_freq <- election_words %>%
  count(type, period, word) %>%
  group_by(type, period) %>%
  mutate(tf = n / sum(n)) %>%
  ungroup()

# Top 8 words for each type and period
election_top8 <- election_freq %>%
  group_by(type, period) %>%
  slice_max(tf, n = 8, with_ties = FALSE) %>%
  ungroup() %>%
  mutate(
    period = factor(period,
                    levels = c("Before Election",
                               "During Election",
                               "After Election")),
    type = factor(type, levels = c("Fake", "Real"))
  )

# Table
election_top8

# Graph: Top 8 words for each news type and election period

print(ggplot(election_top8,
             aes(x = reorder_within(word, tf, list(type, period)),
                 y = tf,
                 fill = type)) +
        geom_col(show.legend = FALSE) +
        facet_wrap(~type + period,
                   scales = "free_y",
                   ncol = 3,
                   drop = FALSE) +
        scale_x_reordered() +
        coord_flip() +
        labs(title = "Top 8 Words Before, During, and After the Election",
             x = NULL,
             y = "Term Frequency") +
        theme_minimal() +
        theme(axis.text.y = element_text(face = "bold")))

# ------------------------------------------------------------------------------
# PART 3: TF-IDF
# ------------------------------------------------------------------------------

# Here we treat Fake and Real as two document groups,
# Shared words receive zero weight in this two-group version.
# This finds exclusive vocabulary, not necessarily the best distinguishing words.
# Use the frequency difference panels for words shared by both groups.

tfidf_group <- news_words %>%
  count(type, word) %>%
  bind_tf_idf(word, type, n)

# Top 8 TF-IDF words in each group
top_tfidf <- tfidf_group %>%
  group_by(type) %>%
  slice_max(tf_idf, n = 8, with_ties = FALSE) %>%
  ungroup()

# Table
top_tfidf

# Graph: similar to slide style
print(ggplot(top_tfidf,
             aes(x = reorder_within(word, tf_idf, type),
                 y = tf_idf,
                 fill = type)) +
        geom_col(show.legend = FALSE) +
        facet_wrap(~type, scales = "free") +
        scale_x_reordered() +
        coord_flip() +
        labs(title = "TF-IDF: Fake vs. Real News",
             x = NULL,
             y = "Term Frequency - Inverse Document Frequency") +
        theme_minimal() +
        theme(axis.text.y = element_text(face = "bold")))

# ------------------------------------------------------------------------------
# PART 4: CLUSTERING AFTER REMOVING STOPWORDS
# ------------------------------------------------------------------------------

# Use the most common 100 words to build a document-term matrix.
# Each row = one article
# Each column = one word
# Each value = term frequency in that article

top_100_words <- news_words %>%
  count(word, sort = TRUE) %>%
  slice_max(n, n = 100, with_ties = FALSE) %>%
  pull(word)

article_tf <- news_words %>%
  filter(word %in% top_100_words) %>%
  count(id, word) %>%
  group_by(id) %>%
  mutate(tf = n / sum(n)) %>%
  ungroup()

dtm_tf <- article_tf %>%
  select(id, word, tf) %>%
  pivot_wider(names_from = word, values_from = tf, values_fill = 0)

# Save article ids
article_ids_tf <- dtm_tf$id

# Convert to matrix for clustering
mat_tf <- dtm_tf %>%
  select(-id) %>%
  as.matrix()

# K-means clustering with 2 clusters
set.seed(123)
km_tf <- kmeans(mat_tf, centers = 2, nstart = 50)

# Cluster assignments
cluster_assign_tf <- tibble(
  id = article_ids_tf,
  cluster = paste("Cluster", km_tf$cluster)
)

# Compare clusters with actual fake/real labels
cluster_assign_tf %>%
  left_join(News %>% select(id, type), by = "id") %>%
  count(cluster, type) %>%
  group_by(cluster) %>%
  mutate(percent = round(100 * n / sum(n), 2)) %>%
  ungroup() %>%
  print()


# Find top words in each cluster center
cluster_words_tf <- as_tibble(km_tf$centers) %>%
  mutate(cluster = paste("Cluster", row_number())) %>%
  pivot_longer(-cluster, names_to = "word", values_to = "tf") %>%
  group_by(cluster) %>%
  slice_max(tf, n = 8, with_ties = FALSE) %>%
  ungroup()

# Cluster sizes for labels
cluster_sizes_tf <- cluster_assign_tf %>%
  count(cluster)

cluster_words_tf <- cluster_words_tf %>%
  left_join(cluster_sizes_tf, by = "cluster") %>%
  mutate(cluster_label = paste0(cluster, " (N = ", n, ")"))

# Graph
print(ggplot(cluster_words_tf,
             aes(x = reorder_within(word, tf, cluster_label),
                 y = tf,
                 fill = cluster)) +
        geom_col(show.legend = FALSE) +
        facet_wrap(~cluster_label, scales = "free") +
        scale_x_reordered() +
        coord_flip() +
        labs(title = "After Removing Stop Words",
             x = NULL,
             y = "Term Frequency") +
        theme_minimal() +
        theme(axis.text.y = element_text(face = "bold")))

# ------------------------------------------------------------------------------
# PART 5: CLUSTERING WITH TF-IDF
# ------------------------------------------------------------------------------

# Now do clustering using TF-IDF instead of raw term frequency.

article_tfidf <- news_words %>%
  filter(word %in% top_100_words) %>%
  count(id, word) %>%
  bind_tf_idf(word, id, n)

dtm_tfidf <- article_tfidf %>%
  select(id, word, tf_idf) %>%
  pivot_wider(names_from = word, values_from = tf_idf, values_fill = 0)

# Save ids
article_ids_tfidf <- dtm_tfidf$id

# Matrix for clustering
mat_tfidf <- dtm_tfidf %>%
  select(-id) %>%
  as.matrix()

# K-means with 2 clusters
set.seed(123)
km_tfidf <- kmeans(mat_tfidf, centers = 2, nstart = 50)

# Cluster assignments
cluster_assign_tfidf <- tibble(
  id = article_ids_tfidf,
  cluster = paste("Cluster", km_tfidf$cluster)
)

# Compare clusters with actual labels
cluster_assign_tfidf %>%
  left_join(News %>% select(id, type), by = "id") %>%
  count(cluster, type) %>%
  group_by(cluster) %>%
  mutate(percent = round(100 * n / sum(n), 2)) %>%
  ungroup() %>%
  print()


# Top words in each cluster center
cluster_words_tfidf <- as_tibble(km_tfidf$centers) %>%
  mutate(cluster = paste("Cluster", row_number())) %>%
  pivot_longer(-cluster, names_to = "word", values_to = "tf_idf") %>%
  group_by(cluster) %>%
  slice_max(tf_idf, n = 8, with_ties = FALSE) %>%
  ungroup()

# Cluster sizes for labels
cluster_sizes_tfidf <- cluster_assign_tfidf %>%
  count(cluster)

cluster_words_tfidf <- cluster_words_tfidf %>%
  left_join(cluster_sizes_tfidf, by = "cluster") %>%
  mutate(cluster_label = paste0(cluster, " (N = ", n, ")"))

# Graph
print(ggplot(cluster_words_tfidf,
             aes(x = reorder_within(word, tf_idf, cluster_label),
                 y = tf_idf,
                 fill = cluster)) +
        geom_col(show.legend = FALSE) +
        facet_wrap(~cluster_label, scales = "free") +
        scale_x_reordered() +
        coord_flip() +
        labs(title = "Clustering with TF-IDF",
             x = NULL,
             y = "Average TF-IDF") +
        theme_minimal() +
        theme(axis.text.y = element_text(face = "bold")))

# END ==========================================================================

