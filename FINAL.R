install.packages("topicmodels")
install.packages("wordcloud")
library(tm)
library(topicmodels)
library(tidytext)
library(dplyr)
library(stringr)
library("wordcloud")
cleaned_data <- read.csv("D:\\bbc_articles_cleaned.csv", stringsAsFactors = FALSE)
corpus <- Corpus(VectorSource(cleaned_data$cleaned_paragraph))
corpus <- tm_map(corpus, content_transformer(tolower))      # Lowercase text
corpus <- tm_map(corpus, removePunctuation)                  # Remove punctuation
corpus <- tm_map(corpus, removeNumbers)                      # Remove numbers
corpus <- tm_map(corpus, removeWords, stopwords("en"))       # Remove stopwords
corpus <- tm_map(corpus, stripWhitespace)  
corpus <- corpus[sapply(corpus, function(x) nchar(as.character(x)) > 0)]

dtm <- DocumentTermMatrix(corpus)
inspect(dtm[1:5, 1:5]) 
num_topics <- 5  # You can change this number based on your requirement
lda_model <- LDA(dtm, k = num_topics, control = list(seed = 1234))
topics <- terms(lda_model, 10)  # Show top 10 terms for each topic
topics
topic_proportions <- posterior(lda_model)$topics
print(topic_proportions)
topics_df <- as.data.frame(topics)
print(topics_df)
term_freq <- slam::col_sums(dtm)
term_freq_df <- data.frame(
  word = names(term_freq),
  freq = term_freq,
  stringsAsFactors = FALSE
)
term_freq_df <- term_freq_df[order(-term_freq_df$freq), ]
wordcloud(words = term_freq_df$word, freq = term_freq_df$freq, min.freq = 1, 
          scale = c(3, 0.5), colors = "blue")
topic_distribution <- posterior(lda_model)
dominant_topics <- apply(topic_distribution$topics, 1, which.max)
if (length(dominant_topics) == nrow(cleaned_data)) {
  cleaned_data$dominant_topic <- dominant_topics
} else {
  cat("Error: The number of dominant topics does not match the number of documents.")
}
head(cleaned_data)

