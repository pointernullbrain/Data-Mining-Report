
#Installing and loading necessary packages for the project
pacman::p_load(tm,SnowballC,wordcloud,RColorBrewer,syuzhet,ggplot2)

#import text data
#The Struggle for Human Rights by Eleanor Roosevelt
text <- readLines(file.choose())
class(text)

# Keep only lines that are not blank
text_no_blank <- text[trimws(text) != ""]

# Compare the number of lines
cat("Total:", length(text), "| No blank:", length(text_no_blank), "\n")

#changing the format to corpus format
docs <- Corpus(VectorSource(text_no_blank))

#convet the text data to a lower case
docs <- tm_map(docs,content_transformer(tolower))
#remove the stopwords
docs <- tm_map(docs,removeWords,stopwords("english"))
#remove punctuation
docs <- tm_map(docs,removePunctuation)
#text stemming
docs <- tm_map(docs,stemDocument)
#remove unnecessary white space
docs <- tm_map(docs,stripWhitespace)
inspect(docs)

#convert text data to structured data
#term-document matrix to analyze the frequency
dtm <- TermDocumentMatrix(docs)
m <- as.matrix(dtm)
dim(m)

#frequency table 
v <- sort(rowSums(m),decreasing=T) #sorting
d <- data.frame(word=names(v),freq=v) #table in dataframe
cat("Top 30 most frequent words:\n"); print(head(d, n = 30)) #displaying top 30

#plot into wordcloud
windows(10,10) #creating external window for plot
set.seed(12) #for reproducible

wordcloud(words = d$word, freq = d$freq, min.freq = 1,
  max.words = 200, random.order = FALSE,colors = brewer.pal(8, "Dark2"))

#Choose terms relevant to the speech
selected_terms <- c("right","freedom","human")

#Check whether selected terms are in the term-document matrix
selected_terms %in% rownames(dtm)

#Find associated words for each selected term
selected_associations <- findAssocs(
  dtm,
  terms = selected_terms,
  corlimit = 0.3
)

#View all three sets of results
selected_associations

#Calculate a sentiment score for each line of the original text
syuzhet_score <- get_sentiment(text_no_blank, method = "syuzhet")

# Display the scores
syuzhet_score

# Summarize the scores
summary(syuzhet_score)

# Plot their distribution
hist(syuzhet_score,main = "Distribution of Sentiment Scores",
  xlab = "Sentiment score")

# Count sentiment and emotion categories for each line
nrc_results <- get_nrc_sentiment(text_no_blank)

# Combine the counts across all lines
emotion_counts <- colSums(nrc_results)

# Put the totals into a table
emotion_table <- data.frame(category = names(emotion_counts),
  count = as.numeric(emotion_counts))

# Display the table
emotion_table

# Plot the category counts
ggplot(emotion_table, aes(x = category, y = count, fill = category)) +
  geom_col() +
  labs(title = "Sentiment and Emotion Categories in the Speech",
    x = "Category",y = "Count") + theme_minimal()








