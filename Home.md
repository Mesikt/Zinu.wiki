Welcome to the Zinu wiki!
NLP-final-project
1.	Twitter feed text analysis (minimum 2000 tweets)/Other data sources
2.	TF word clouds Unigram Bigram Trigram
3.	TF-IDF word cloud
4.	Sentiment analysis (any one lexicon)
5.	Comparison/Contrast word clouds based on sentiment
6.	Emotional analysis (any one lexicon)
################################# 
Tweet #Climate change 
library(twitteR)
# Change the next four lines based on your own consumer_key, consume_secret, access_token, and access_secret. 
consumer_key <- ""
consumer_secret <- ""
access_token <- ""
access_secret <- ""
#Set up the tweet 
tw = twitteR::searchTwitter("#ClimateChange", n = 2000, since = '2017-01-01', retryOnRateLimit = 1e3)
cl.tweet = twitteR::twListToDF(tw)
save to ccv and read CSV
mytext <- read.csv("path/tweets.csv") 
library(qdap)

# remove non alpha numeric characters 
mytext$text <- iconv(mytext$text, from = "UTF-8", to = "ASCII", sub = "")

#Cleaning corpus - pre_processing
clean_corpus <- function(cleaned_corpus){
  removeURL <- content_transformer(function(x) gsub("(f|ht)tp(s?)://\\S+", "", x, perl=T))
  cleaned_corpus <- tm_map(cleaned_corpus, removeURL)
  cleaned_corpus <- tm_map(cleaned_corpus, content_transformer(replace_abbreviation))
  cleaned_corpus <- tm_map(cleaned_corpus, content_transformer(tolower))
  cleaned_corpus <- tm_map(cleaned_corpus, removePunctuation)
  cleaned_corpus <- tm_map(cleaned_corpus, removeNumbers)
  cleaned_corpus <- tm_map(cleaned_corpus, removeWords, stopwords("english"))
# available stopwords
  stopwords::stopwords()
  cleaned_corpus <- tm_map(cleaned_corpus, stemDocument,language = "english")
  cleaned_corpus <- tm_map(cleaned_corpus, stripWhitespace)
  return(cleaned_corpus)
}
# Term Frequency
term_frequency <- rowSums(TDM_reviews_m)
# Sort term_frequency in descending order
term_frequency <- sort(term_frequency,dec=TRUE)
# View the top 20 most common words
top10 <- term_frequency[1:20]
# Plot a barchart of the 20 most common words
barplot(top10,col="darkorange",las=2)
############Unigram Word Cloud
library(RWeka)
library(wordcloud)
term_frequency[1:10]
# **Create word_freqs unigram**
word_freqs <- data.frame(term = names(term_frequency), num = term_frequency)
# Create a wordcloud for the values in word_freqs
wordcloud(word_freqs$term, word_freqs$num,min.freq=20,max.words=2000,colors=brewer.pal(8, "Paired"))
