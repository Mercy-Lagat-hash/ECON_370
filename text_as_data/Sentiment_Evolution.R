library(tidyverse)
library(tidytext)
library(tm)
library(lubridate)
library(dplyr)
setwd("/Users/mercylagat/Documents/ECON_370/TEXT_AS_DATA")
Fake_news <- read_csv("Fake.csv")
True_news <- read_csv("True.csv")

Fake_news$is_fake <- 1
True_news$is_fake <- 0

news_df <- bind_rows(Fake_news, True_news) %>%
  mutate(id = row_number())
##standardizing dates
news_df <- news_df %>%
  mutate(
    clean_date = as.Date(parse_date_time(
      as.character(date),
      orders = c("bdy", "Bdy", "mdy", "ymd"),
      locale = "C",
      quiet = TRUE
    ))
  )
## removing the 10 articles with malformed dates and texts
news_df <- news_df %>%
  filter(!is.na(clean_date))
##TOKENIZING
news_words <- news_df %>% 
  select(id, text) %>% 
  unnest_tokens(word, text) %>% # tokenize
  filter(str_detect(word, "[a-zA-Z]")) %>%# remove tokens containing no letters
  anti_join(stop_words)
count(news_words, word) %>% arrange(desc(n))
# words
# trump      118392
# 2 president   53978
# 3 u.s         49507
# 4 people      41141
# 5 reuters     29344
# 6 donald      27627
# 7 government  27436
# 8 house       27134
# 9 clinton     26200
# 10 republican  25372

##NET SENTIMENTS
## word counts (to normalize net sentiment scores by article length)
word_counts <- news_df %>% 
  select(id, text) %>% 
  unnest_tokens(word, text) %>% 
  count(id) %>% 
  rename(word_count = n)

## calculate bing net sentiment scores normalized by text length
bing_scores <- news_words %>% 
  inner_join(get_sentiments("bing"), join_by(word)) %>% 
  count(id, sentiment) %>%
  pivot_wider(names_from = sentiment, values_from = n, values_fill = 0) %>% 
  mutate(sentiment = positive - negative) %>% 
  left_join(word_counts, join_by(id)) %>% 
  mutate(sentiment = 100 * (sentiment / word_count))

news_df<- news_df %>% left_join(bing_scores, by="id")  
##creating data frame with article specific scores
news_sentiments <- news_df %>%
  filter(!is.na(sentiment)) %>%
  select(id, text, is_fake, subject, clean_date, sentiment)


#TOPIC SENTIMENTS
word_sentiment <- function(news_df, words) {
  pattern <- paste0("\\b(", paste(words, collapse = "|"), ")s?\\b")
  news_df %>% 
    filter(str_detect(text, regex(pattern, ignore_case = TRUE))) %>% 
    filter(!is.na(sentiment)) %>%
    summarize(n_papers = n(),mean_sentiment = if (n() == 0) NA_real_ else mean(sentiment))
}
###GENERAL
general_topic_sentiments <- bind_rows(
  # IMMIGRATION
  word_sentiment(news_sentiments,
                 c("immigration", "immigrant", "migrant", "refugee",
                   "asylum", "deportation", "undocumented", "border")) %>%
    mutate(topic = "Immigration"),
 
  # DEMOCRATIC POLITICS
  word_sentiment(news_sentiments,
                 c("Democrat", "Democratic", "Obama", "Hillary",
                   "Clinton", "Pelosi")) %>%
    mutate(topic = "Democratic politics"),
  
  # REPUBLICAN POLITICS
  word_sentiment(news_sentiments,
                 c("Republican", "GOP", "Trump", "Pence",
                   "McConnell", "Ryan")) %>%
    mutate(topic = "Republican politics"),
  
  # RACE AND IDENTITY
  word_sentiment(news_sentiments,
                 c("race", "racial", "racism", "racist",
                   "African American", "Black American", "Hispanic",
                   "Hispanics", "Latino", "Latinos", "indigenous",
                   "discrimination", "minority", "minorities")) %>%
    mutate(topic = "Race and identity"),
  
  # ECONOMY AND JOBS
  word_sentiment(news_sentiments,
                 c("economy", "economic", "business", "employment",
                   "job", "industry", "investment")) %>%
    mutate(topic = "Economy and Jobs")
) %>%
  select(topic, n_papers, mean_sentiment) %>%
  arrange(desc(mean_sentiment))
topic_plot <- ggplot(general_topic_sentiments,
                     aes(reorder(topic, mean_sentiment),
                         mean_sentiment,
                         fill = mean_sentiment > 0)) +
  geom_col() +
  coord_flip() +
  scale_fill_manual(values = c("red", "darkgreen"),
                    labels = c("Negative", "Positive")) +
  labs(title = "Sentiment Across News Topics",
       x = "Topic",
       y = "Mean Sentiment",
       fill = "Sentiment") +
  theme_minimal()

topic_plot
ggsave(
  "topic_sentiments.pdf",
  plot = topic_plot,
  width = 8,
  height = 6
)
####SEPARATING BY TRUE OR FAKE NEWS
##Separating sentiments for true and fake news
true_sentiments <- news_sentiments %>%
  filter(is_fake == 0)

fake_sentiments <- news_sentiments %>%
  filter(is_fake == 1)
##Identifying topics
topic_sentiments <- bind_rows(
  # IMMIGRATION
  word_sentiment(true_sentiments,
                 c("immigration", "immigrant", "migrant", "refugee",
                   "asylum", "deportation", "undocumented", "border")) %>%
    mutate(topic = "Immigration", news_type = "True"),
  
  word_sentiment(fake_sentiments,
                 c("immigration", "immigrant", "migrant", "refugee",
                   "asylum", "deportation", "undocumented", "border")) %>%
    mutate(topic = "Immigration", news_type = "Fake"),
  
  # DEMOCRATIC POLITICS
  word_sentiment(true_sentiments,
                 c("Democrat", "Democratic", "Obama", "Hillary",
                   "Clinton", "Pelosi")) %>%
    mutate(topic = "Democratic politics", news_type = "True"),
  
  word_sentiment(fake_sentiments,
                 c("Democrat", "Democratic", "Obama", "Hillary",
                   "Clinton", "Pelosi")) %>%
    mutate(topic = "Democratic politics", news_type = "Fake"),
  
  # REPUBLICAN POLITICS
  word_sentiment(true_sentiments,
                 c("Republican", "GOP", "Trump", "Pence",
                   "McConnell", "Ryan")) %>%
    mutate(topic = "Republican politics", news_type = "True"),
  
  word_sentiment(fake_sentiments,
                 c("Republican", "GOP", "Trump", "Pence",
                   "McConnell", "Ryan")) %>%
    mutate(topic = "Republican politics", news_type = "Fake"),
  
  # RACE AND IDENTITY
  word_sentiment(true_sentiments,
                 c("race", "racial", "racism", "racist",
                   "African American", "Black American", "Hispanic",
                   "Hispanics", "Latino", "Latinos", "indigenous",
                   "discrimination", "minority", "minorities")) %>%
    mutate(topic = "Race and identity", news_type = "True"),
  
  word_sentiment(fake_sentiments,
                 c("race", "racial", "racism", "racist",
                   "African American", "Black American", "Hispanic",
                   "Hispanics", "Latino", "Latinos", "indigenous",
                   "discrimination", "minority", "minorities")) %>%
    mutate(topic = "Race and identity", news_type = "Fake"),
  
  # ECONOMY AND JOBS
  word_sentiment(true_sentiments,
                 c("economy", "economic", "business", "employment",
                   "job", "industry", "investment")) %>%
    mutate(topic = "Economy and Jobs", news_type = "True"),
  
  word_sentiment(fake_sentiments,
                 c("economy", "economic", "business", "employment",
                   "job", "industry", "investment")) %>%
    mutate(topic = "Economy and Jobs", news_type = "Fake"),
  
  # HEALTHCARE
  word_sentiment(true_sentiments,
                 c("health", "healthcare", "medical", "hospital",
                   "doctor", "treatment")) %>%
    mutate(topic = "Healthcare", news_type = "True"),
  
  word_sentiment(fake_sentiments,
                 c("health", "healthcare", "medical", "hospital",
                   "doctor", "treatment")) %>%
    mutate(topic = "Healthcare", news_type = "Fake")
  
) %>%
  select(topic, news_type, n_papers, mean_sentiment) %>%
  arrange(topic, news_type)
## BAR GRAPH
comparison_plot<-ggplot(topic_sentiments,
       aes(x = topic, y = mean_sentiment, fill = news_type)) +
  geom_col(position = "dodge") +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(
    title = "Sentiment Across News Topics",
    x = "Topic",
    y = "Mean Net Sentiment",
    fill = "News Type"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
ggsave(
  "comparison_sentiments.png",
  plot = comparison_plot,
  width = 8,
  height = 6
)



##EVOLUTION/INNOVATION




cutoff_date <- as.Date("2016-11-08")
early_df <- news_df %>%
  filter(clean_date < cutoff_date)

late_df <- news_df %>%
  filter(clean_date >= cutoff_date)
##separating by type of news 
early_fake <- early_df %>% filter(is_fake == 1)
late_fake <- late_df %>% filter(is_fake == 1)

early_true <- early_df %>% filter(is_fake == 0)
late_true <- late_df %>% filter(is_fake == 0)

#  TOKENIZE INTO TRIGRAMS

make_trigrams <- function(data) {
  data %>%
    select(id, text) %>%
    unnest_tokens(trigram, text, token = "ngrams", n = 3) %>%
    filter(str_detect(trigram, "^[a-zA-Z ]+$")) %>%
    separate_wider_delim(
      trigram, delim = " ",
      names = c("word_1", "word_2", "word_3")
    ) %>%
    mutate(
      sw_1 = word_1 %in% stop_words$word,
      sw_2 = word_2 %in% stop_words$word,
      sw_3 = word_3 %in% stop_words$word
    ) %>%
    filter(!sw_1, !sw_3) %>%
    unite(trigram, word_1, word_2, word_3, sep = " ") %>%
    distinct(id, trigram) %>%
    count(trigram, name = "n") %>%
    mutate(share = n / nrow(data))
}
# FAKE NEWS
early_fake_trigrams <- make_trigrams(early_fake)

late_fake_trigrams <- make_trigrams(late_fake) %>%
  filter(n >= 10)


# TRUE NEWS
early_true_trigrams <- make_trigrams(early_true)

late_true_trigrams <- make_trigrams(late_true) %>%
  filter(n >= 10)


# NEW TRIGRAMS IN FAKE NEWS

new_fake_trigrams <- late_fake_trigrams %>%
  anti_join(early_fake_trigrams, by = "trigram") %>%
  arrange(desc(share))


# NEW TRIGRAMS IN TRUE NEWS

new_true_trigrams <- late_true_trigrams %>%
  anti_join(early_true_trigrams, by = "trigram") %>%
  arrange(desc(share))

#GRAPH TRIGRAM EVOLUTION
plot_trigram <- function(top_trigram, file_name) {
  
  # Find articles containing the trigram
  top_papers <- news_df %>%
    filter(clean_date >= as.Date("2016-01-01"),
           clean_date < as.Date("2018-01-01")) %>%
    mutate(
      month = lubridate::floor_date(clean_date, "month"),
      text_clean = str_to_lower(
        str_squish(str_replace_all(text, "[^a-zA-Z]+", " "))
      )
    ) %>%
    filter(str_detect(
      text_clean,
      regex(paste0("\\b", top_trigram, "\\b"))
    )) %>%
    distinct(id, month, is_fake)
  
  # Count articles containing the trigram
  papers_by_month <- top_papers %>%
    count(month, is_fake, name = "papers")
  
  # Calculate share of articles
  monthly_share <- news_df %>%
    filter(clean_date >= as.Date("2016-01-01"),
           clean_date < as.Date("2018-01-01")) %>%
    mutate(month = lubridate::floor_date(clean_date, "month")) %>%
    count(month, is_fake, name = "total") %>%
    left_join(papers_by_month, by = c("month", "is_fake")) %>%
    mutate(
      share = replace_na(papers, 0) / total * 100,
      news_type = if_else(is_fake == 1, "Fake", "True")
    )
  
  # Graph
  topic_plot <- ggplot(
    monthly_share,
    aes(month, share, color = news_type, group = news_type)
  ) +
    geom_line() +
    geom_point() +
    labs(
      title = paste("Evolution of:", top_trigram),
      x = "Month",
      y = "Share of Articles (%)",
      color = "News Type"
    ) +
    theme_minimal()
  
  print(topic_plot)
  
  ggsave(file_name, topic_plot, width = 8, height = 5)
  
  return(topic_plot)
}


##Plotting topics of interest

plot_trigram("muslim |muslim majority countries| islam",
             "muslim_majority.pdf")
plot_trigram("immigration|immigrant|migrant|refugee",
             "immigration_evolution.pdf")
plot_trigram("obamacare|affordable care act|medicaid",
             "health_policy_evolution.pdf")
plot_trigram("pope francis| pope| religion",
             "Pope_Francis_evolution.png")


