
#Installing and loading necessary packages for the project
pacman::p_load(tm,SnowballC,wordcloud,RColorBrewer,syuzhet,ggplot2, tidyverse, textstem)

#import text data
#The Struggle for Human Rights by Eleanor Roosevelt
text <- DirSource(choose.dir())
class(text)

# Keep only lines that are not blank
#text_no_blank <- text[trimws(text) != ""]

# Compare the number of lines
#cat("Total:", length(text), "| No blank:", length(text_no_blank), "\n")

#changing the format to corpus format
docs <- VCorpus(text)


docs <- tm_map(docs, content_transformer(function(x)
  gsub("'s|'re|'ve|'ll|'d|'m", "",x)))

#convet the text data to a lower case
docs <- tm_map(docs,content_transformer(tolower))

#remove the stopwords
docs <- tm_map(docs,removeWords,stopwords("english"))

#remove punctuation
docs <- tm_map(docs,removePunctuation)

#text stemming
docs <- tm_map(docs,content_transformer(lemmatize_strings))

#remove unnecessary white space
docs <- tm_map(docs,stripWhitespace)
content(docs[[1]])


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
selected_terms <- c("people","will","man")

#Check whether selected terms are in the term-document matrix
selected_terms %in% rownames(dtm)

#Find associated words for each selected term
selected_associations <- findAssocs(
  dtm,
  terms = selected_terms,
  corlimit = 0.3
)

#View top 10 highest associations of all three sets of results
head(selected_associations$people, 10)
head(selected_associations$will, 10)
head(selected_associations$man, 10)



#[----------SENTIMENT ANALYSIS----------]#

files <- text$filelist
length(files)   # should be 39

# Read each file, drop blank lines, score every line
sentiment_df <- bind_rows(lapply(files, function(f) {
  lines <- readLines(f, encoding = "UTF-8", warn = FALSE)
  lines <- lines[trimws(lines) != ""]
  if (length(lines) == 0) return(NULL)   # skip empty files
  
  data.frame(file    = basename(f),
             line_no = seq_along(lines),
             text    = lines,
             syuzhet = get_sentiment(lines, method = "syuzhet"),
             stringsAsFactors = FALSE)
}))

# Overall distribution of line scores across all files
head(sentiment_df, 20)
summary(sentiment_df$syuzhet)
mean(sentiment_df$syuzhet == 0)   # share of lines with no lexicon match

hist(sentiment_df$syuzhet, main = "Distribution of Sentiment Scores",
     xlab = "Sentiment score")

# One row per file: average and total sentiment
file_summary <- sentiment_df %>%
  group_by(file) %>%
  summarise(n_lines    = n(),
            mean_score = mean(syuzhet),
            total      = sum(syuzhet)) %>%
  arrange(desc(mean_score))
file_summary

ggplot(file_summary, aes(x = reorder(file, mean_score), y = mean_score)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(title = "Average Sentiment Score by File", x = "File", y = "Mean score") +
  theme_minimal()

# ---- NRC emotions ----
nrc_results <- get_nrc_sentiment(sentiment_df$text)

# Totals across all files
emotion_counts <- colSums(nrc_results)
emotion_table <- data.frame(category = names(emotion_counts),
                            count = as.numeric(emotion_counts))
emotion_table

ggplot(emotion_table, aes(x = category, y = count, fill = category)) +
  geom_col() +
  labs(title = "Sentiment and Emotion Categories in the Speeches",
       x = "Category", y = "Count") +
  theme_minimal()

# motions per file
nrc_by_file <- bind_cols(file = sentiment_df$file, nrc_results) %>%
  group_by(file) %>%
  summarise(across(everything(), sum))
nrc_by_file








