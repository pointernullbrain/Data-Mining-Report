# Installing and loading necessary packages for the project
pacman::p_load(tm,SnowballC,wordcloud,RColorBrewer,syuzhet,ggplot2, tidyverse, textstem, cluster, proxy)

# import text data
# The Struggle for Human Rights by Eleanor Roosevelt
text <- DirSource(choose.dir())
class(text)

# Keep only lines that are not blank
# text_no_blank <- text[trimws(text) != ""]

# Compare the number of lines
# cat("Total:", length(text), "| No blank:", length(text_no_blank), "\n")

# changing the format to corpus format
docs <- VCorpus(text)


docs <- tm_map(docs, content_transformer(function(x)
  gsub("'s|'re|'ve|'ll|'d|'m", "", x)))

# convert the text data to a lower case
docs <- tm_map(docs, content_transformer(tolower))

# remove the stop words
docs <- tm_map(docs, removeWords, stopwords("english"))

#remove punctuation
docs <- tm_map(docs, removePunctuation)

# text stemming
docs <- tm_map(docs,content_transformer(lemmatize_strings))

# remove unnecessary white space
docs <- tm_map(docs, stripWhitespace)
content(docs[[1]])

# convert text data to structured data
# term-document matrix to analyze the frequency
dtm <- TermDocumentMatrix(docs)
m <- as.matrix(dtm)
dim(m)

# frequency table 
v <- sort(rowSums(m),decreasing = T)                         # sorting
d <- data.frame(word = names(v),freq= v)                     # table in data frame
cat("Top 30 most frequent words:\n"); print(head(d, n = 30)) # displaying top 30

# plot into word cloud
windows(10,10) # creating external window for plot
set.seed(12)   # for reproducible

wordcloud(words = d$word, freq = d$freq, min.freq = 1,
  max.words = 200, random.order = FALSE, colors = brewer.pal(8, "Dark2"))

# Choose terms relevant to the speech
selected_terms <- c("people", "will", "man")

# Check whether selected terms are in the term-document matrix
selected_terms %in% rownames(dtm)

# Find associated words for each selected term
selected_associations <- findAssocs(dtm, terms = selected_terms, corlimit = 0.3)

# View top 10 highest associations of all three sets of results
head(selected_associations$people, 10)
head(selected_associations$will, 10)
head(selected_associations$man, 10)

#[----------SENTIMENT ANALYSIS----------]#

files <- text$filelist
length(files)          # should be 39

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

# NRC emotion classification

# Apply NRC classification to the original nonblank lines
nrc_results <- get_nrc_sentiment(sentiment_df$text)

# Combine the file/line information with NRC results
nrc_line_results <- bind_cols(
  sentiment_df %>% select(file, line_no),
  nrc_results
)

# Total counts across all speeches
emotion_counts <- colSums(nrc_results)
emotion_table <- data.frame(category = names(emotion_counts), count = as.numeric(emotion_counts))
print(emotion_table)

# Plot of all classifications collectively
ggplot(emotion_table, aes(x = category, y = count, fill = category)) +
  geom_col() +
  labs(title = "Sentiment and Emotion Categories in the Speeches",
       x = "Category", y = "Count") +
  theme_minimal()

# Positive and Negative Sentiment Categories
positive_negative_table <- emotion_table %>%
  filter(category %in% c("positive", "negative")) %>%
  mutate(category = factor(category, levels = c("positive", "negative")))

ggplot(positive_negative_table, aes(x = category, y = count, fill = category)) +
  geom_col(show.legend = FALSE) +
  labs(title = "Positive and Negative Sentiment in the Speeches", x = "Sentiment category",
    y = "Count") +
  theme_minimal()

# Rest of the NRC emotion categories
emotion_only_table <- emotion_table %>%
  filter(category %in% c(
      "anger", "anticipation", "disgust", "fear",
      "joy", "sadness", "surprise", "trust"
    )
  )

ggplot(emotion_only_table, aes(x = category, y = count, fill = category)) +
  geom_col(show.legend = FALSE) +
  labs(title = "Emotion Categories in the Speeches", x = "Emotion category", y = "Count") +
  theme_minimal()

# NRC Category counts by speech
nrc_by_file <- nrc_line_results %>%
  group_by(file) %>%
  summarise(across(c(anger, anticipation, disgust, fear, joy, 
                     sadness, surprise, trust, negative, positive), sum), .groups = "drop")

cat("NRC category counts by speech:\n")
print(nrc_by_file)


#[----------TEXT CLUSTERING----------]#

# Present text data numerically as weighted TF-IDF
speech_tfidf<- weightTfIdf(dtm)
speech_tfidf <- removeSparseTerms(speech_tfidf, 0.95)
speech_matrix <- t(as.matrix(speech_tfidf)) 

# Drop any document that ended up with all zeros (would give NaN when normalizing)
speech_matrix <- speech_matrix[rowSums(speech_matrix) > 0, , drop = FALSE]

# Scale each document to unit length
speech_norm <- speech_matrix / sqrt(rowSums(speech_matrix^2))

# Cosine distance matrix (1 - cosine similarity), clamped at 0
cos_dist <- pmax(1 - tcrossprod(speech_norm), 0)
dist_mat <- as.dist(cos_dist)

# Sanity check: both should equal the number of speeches
attr(dist_mat, "Size")
nrow(speech_norm)

truth.K <- 8
set.seed(12)
clustering.kmeans <- kmeans(speech_norm, centers = truth.K, nstart = 25)

# Coordinates for the plot (classical MDS on the cosine distance matrix)
coords <- cmdscale(dist_mat, k = 2)
clusters <- clustering.kmeans$cluster

# Speech titles from the file names (drops the .txt extension)
titles <- tools::file_path_sans_ext(rownames(speech_norm))
ids <- seq_along(titles)

cols <- c("tomato", "steelblue", "darkgreen", "orange", "purple",
          "brown", "deeppink", "gray40")[seq_len(max(clusters))]

windows(10, 10)

# Two panels: plot on the left, legend on the right
layout(matrix(1:2, nrow = 1), widths = c(2, 1.3))


# --- Panel 1: cluster plot ---
par(mar = c(4, 4, 3, 1))
plot(coords, type = "n", xlab = "Dimension 1", ylab = "Dimension 2",
     main = "K-means Cluster Plot of Speeches")

# Shaded hull around each cluster
for (k in sort(unique(clusters))) {
  pts <- coords[clusters == k, , drop = FALSE]
  if (nrow(pts) >= 3) {
    hull <- chull(pts)
    polygon(pts[hull, ], col = adjustcolor(cols[k], alpha.f = 0.15),
            border = cols[k])
  }
}

# Points numbered by speech
points(coords, pch = 19, col = cols[clusters], cex = 2.2)
text(coords, labels = ids, col = "white", cex = 0.6, font = 2)


# --- Panel 2: legend listing the speech titles ---
par(mar = c(0, 0, 3, 0))
plot.new()
legend("topleft",
       legend = paste0(ids, ". ", titles),
       text.col = cols[clusters],
       bty = "n", cex = 0.7, y.intersp = 1.1,
       title = "Speeches (colored by cluster)")

layout(1)   # reset the plotting layout

# Choosing K with silhouette
sil <- sapply(2:8, function(k) {
  km <- kmeans(speech_norm, centers = k, nstart = 25)
  mean(silhouette(km$cluster, dist_mat)[, 3])
})
data.frame(k = 2:8, avg_silhouette = sil)



