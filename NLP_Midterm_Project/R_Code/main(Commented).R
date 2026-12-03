# Dataset verification

training_raw <- read.csv(
  "Dataset/twitter_training.csv",
  header = FALSE,
  stringsAsFactors = FALSE,
  na.strings = c("", "NA"),
  fileEncoding = "UTF-8"
)

dim(training_raw)
head(training_raw, 10)
str(training_raw)
names(training_raw)
summary(training_raw)

colnames(training_raw) <- c(
  "Tweet_ID",
  "Entity",
  "Sentiment",
  "Tweet_Text"
)

head(training_raw, 10)
str(training_raw)

nrow(training_raw)
ncol(training_raw)

# -------------------------------------------------------------
# Entity count
# -------------------------------------------------------------

entity_counts <- sort(
  table(training_raw$Entity),
  decreasing = TRUE
)
length(entity_counts)

head(entity_counts, 32)

# ---------------------------------------------------------------
# Dataset 
# ---------------------------------------------------------------

range(training_raw$Tweet_ID, na.rm = TRUE) # na.rm = TRUE mane amra NA value chara count kortesi. NA gulo baad dicchi.

text_lengths <- nchar(training_raw$Tweet_Text)
range(text_lengths, na.rm = TRUE)

# ---------------------------------------------------
# Missing value Analysis
# ---------------------------------------------------

colSums(is.na(training_raw)) 
sum(trimws(training_raw$Tweet_Text) == "", na.rm = TRUE)
sum(training_raw$Tweet_Text == "", na.rm = TRUE)

problematic_text_rows <- is.na(training_raw$Tweet_Text) |
  (!is.na(training_raw$Tweet_Text) & trimws(training_raw$Tweet_Text) == "")

sum(problematic_text_rows)
head(training_raw[problematic_text_rows, ], 10)

total_rows <- nrow(training_raw)

problematic_rows <- sum(problematic_text_rows)

remaining_rows <- total_rows - problematic_rows

cat("Total Rows:", total_rows, "\n")
cat("Problematic Rows:", problematic_rows, "\n")
cat("Remaining Rows:", remaining_rows, "\n")
cat("Problematic Percentage:", round((problematic_rows / total_rows) * 100, 2), "%\n")

missing_count <- colSums(is.na(training_raw))
missing_percentage <- round(
  (missing_count / nrow(training_raw)) * 100,
  2
)
missing_summary <- data.frame(
  Column = names(missing_count),
  Missing_Count = as.numeric(missing_count),
  Missing_Percentage = as.numeric(missing_percentage)
)
print(missing_summary)

barplot(
  missing_summary$Missing_Count,
  names.arg = missing_summary$Column,
  main = "Missing Values in Each Column",
  xlab = "Columns",
  ylab = "Number of Missing Values",
  col = "skyblue",
  las = 1
)

# --------------------------------------------------------------------
# Duplicate Rows Analysis
# --------------------------------------------------------------------

duplicate_rows <- duplicated(training_raw)
sum(duplicate_rows)

valid_tweets <- training_raw$Tweet_Text[
  !is.na(training_raw$Tweet_Text) &
    trimws(training_raw$Tweet_Text) != ""
]
sum(duplicated(valid_tweets))

tweet_frequency <- sort(
  table(valid_tweets),
  decreasing = TRUE
)
head(tweet_frequency, 10)

total_rows <- nrow(training_raw)
duplicate_count <- sum(duplicated(training_raw))
duplicate_percentage <- round(
  (duplicate_count / total_rows) * 100,
  2
)
cat("Total Rows:", total_rows, "\n")
cat("Duplicate Rows:", duplicate_count, "\n")
cat("Duplicate Percentage:", duplicate_percentage, "%\n")

total_valid_tweets <- length(valid_tweets)
duplicate_text_count <- sum(duplicated(valid_tweets))
duplicate_text_percentage <- round(
  (duplicate_text_count / total_valid_tweets) * 100,
  2
)
cat("Total Valid Tweets:", total_valid_tweets, "\n")
cat("Duplicate Tweet Texts:", duplicate_text_count, "\n")
cat("Duplicate Text Percentage:", duplicate_text_percentage, "%\n")

head(tweet_frequency, 15)

# small tweets

word_counts <- lengths(strsplit(trimws(valid_tweets), "\\s+"))
table(word_counts <= 2)

# --------------------------------------------------------------
# Noise Analysis
# --------------------------------------------------------------

url_count <- sum(grepl("https?://|www\\.", valid_tweets, ignore.case = TRUE))
mention_count <- sum(grepl("@[A-Za-z0-9_]+", valid_tweets))
hashtag_count <- sum(grepl("#", valid_tweets, fixed = TRUE))

cat("Tweets containing URLs:", url_count, "\n")
cat("Tweets containing Mentions:", mention_count, "\n")
cat("Tweets containing Hashtags:", hashtag_count, "\n")

#percentage
url_percentage <- round((url_count / length(valid_tweets)) * 100, 2)
mention_percentage <- round((mention_count / length(valid_tweets)) * 100, 2)
hashtag_percentage <- round((hashtag_count / length(valid_tweets)) * 100, 2)

cat("URL Percentage:", url_percentage, "%\n")
cat("Mention Percentage:", mention_percentage, "%\n")
cat("Hashtag Percentage:", hashtag_percentage, "%\n")

# special character

special_char_count <- sum(
  grepl("[^A-Za-z0-9[:space:]]", valid_tweets)
)
special_char_percentage <- round(
  (special_char_count / length(valid_tweets)) * 100,
  2
)
cat("Tweets containing Special Characters:", special_char_count, "\n")
cat("Special Character Percentage:", special_char_percentage, "%\n")

# <unk> check
unknown_token_count <- sum(grepl("<unk>", valid_tweets, fixed = TRUE))
unknown_token_percentage <- round(
  (unknown_token_count / length(valid_tweets)) * 100,
  2
)
cat("Tweets containing <unk>:", unknown_token_count, "\n")
cat("Percentage:", unknown_token_percentage, "%\n")

unk_tweets <- valid_tweets[
  grepl("<unk>", valid_tweets, fixed = TRUE)
]
head(unk_tweets, 10)

noise_counts_before <- c(
  URL = url_count,
  Mentions = mention_count,
  Hashtags = hashtag_count,
  Unknown_Tokens = unknown_token_count
)

par(mar = c(10, 4, 4, 2) + 0.1)
barplot(
  noise_counts_before,
  main = "Noise Characteristics",
  xlab = "",
  ylab = "Number of Tweets",
  col = c("skyblue", "green", "orange", "purple"),
  las = 2
)
mtext("Noise Type", side = 1, line = 6)

# ---------------------------------------------------------------------------------------
# Outlier Analysis
# ---------------------------------------------------------------------------------------

tweet_lengths <- nchar(valid_tweets)
summary(tweet_lengths)

Q1 <- quantile(tweet_lengths, 0.25)
Q3 <- quantile(tweet_lengths, 0.75)

IQR_value <- IQR(tweet_lengths)

lower_limit <- Q1 - 1.5 * IQR_value
upper_limit <- Q3 + 1.5 * IQR_value
outlier_count <- sum(
  tweet_lengths < lower_limit |
    tweet_lengths > upper_limit
)

cat("IQR:", IQR_value, "\n")
cat("Lower Limit:", lower_limit, "\n")
cat("Upper Limit:", upper_limit, "\n")
cat("Outlier Count:", outlier_count, "\n")

boxplot(
  tweet_lengths,
  main = "Tweet Length Distribution",
  ylab = "Number of Characters",
  col = "lightblue"
)

# ------------------------------------------------------------------------------
# Invalid Value Analysis
# ------------------------------------------------------------------------------

expected_sentiments <- c(
  "Positive",
  "Negative",
  "Neutral",
  "Irrelevant"
)

invalid_sentiments <- training_raw$Sentiment[
  !training_raw$Sentiment %in% expected_sentiments
]
table(invalid_sentiments)
length(invalid_sentiments)

# ------------------------------------------------------------------------------
# Entity Column Validity
# ------------------------------------------------------------------------------

sum(is.na(training_raw$Entity))
sum(trimws(training_raw$Entity) == "", na.rm = TRUE)
length(unique(training_raw$Entity))

# ------------------------------------------------------------------------------
# Tweet_ID Validity 
# ------------------------------------------------------------------------------

sum(is.na(training_raw$Tweet_ID))
sum(training_raw$Tweet_ID <= 0, na.rm = TRUE)
sum(training_raw$Tweet_ID != floor(training_raw$Tweet_ID), na.rm = TRUE)
range(training_raw$Tweet_ID, na.rm = TRUE)

# ------------------------------------------------------------------------------
# Class Distribution
# ------------------------------------------------------------------------------

# Sentiment class count

table(training_raw$Sentiment)

sentiment_counts <- table(training_raw$Sentiment)
par(mgp = c(3, 0.5, 0))
barplot(
  sentiment_counts,
  main = "Sentiment Class Distribution",
  xlab = "Sentiment Class",
  ylab = "Number of Tweets",
  col = "skyblue",
  las = 1
)

sentiment_percentage <- round(
  prop.table(table(training_raw$Sentiment)) * 100,
  2
)
print(sentiment_percentage)

# ------------------------------------------------------------------------------
# Unnormalized Scale Analysis
# ------------------------------------------------------------------------------

sapply(training_raw, class)

# ------------------------------------------------------------------------------
# Statistical Description Analysis
# Descriptive Statistics
# ------------------------------------------------------------------------------

tweet_lengths <- nchar(valid_tweets)
tweet_mode <- as.numeric(
  names(which.max(table(tweet_lengths)))
)

tweet_statistics <- data.frame(
  Mean = mean(tweet_lengths),
  Median = median(tweet_lengths),
  Mode = tweet_mode,
  Standard_Deviation = sd(tweet_lengths),
  Minimum = min(tweet_lengths),
  Maximum = max(tweet_lengths),
  Q1 = quantile(tweet_lengths, 0.25),
  Q2 = quantile(tweet_lengths, 0.50),
  Q3 = quantile(tweet_lengths, 0.75),
  IQR = IQR(tweet_lengths)
)
print(round(tweet_statistics, 2))


# ------------------------------------------------------------------------------
# Frequency Analysis
# ------------------------------------------------------------------------------

# sentiment
sentiment_frequency <- table(training_raw$Sentiment)
print(sentiment_frequency)

# entity
entity_frequency <- sort(
  table(training_raw$Entity),
  decreasing = TRUE
)
print(entity_frequency)

# Entity - Frequency Barchart
par(mar = c(10, 4, 4, 2))
barplot(
  entity_frequency,
  main = "Tweet Distribution Across Entities",
  xlab = "",
  ylab = "Number of Tweets",
  col = "skyblue",
  las = 2,
  cex.names = 0.65
)
mtext("Entity", side = 1, line = 6)

# tweet length distribution
hist(
  tweet_lengths,
  main = "Distribution of Tweet Lengths",
  xlab = "Number of Characters",
  ylab = "Frequency",
  col = "skyblue",
  breaks = 30
)

# Sentiment vs Entity Analysis
sentiment_entity_table <- table(
  training_raw$Entity,
  training_raw$Sentiment
)
print(sentiment_entity_table)

par(mar = c(10, 4, 4, 9), xpd = TRUE)

par(mar = c(10, 4, 4, 2), xpd = FALSE)

barplot(
  t(sentiment_entity_table),
  beside = FALSE,
  main = "Sentiment Distribution Across Entities",
  xlab = "",
  ylab = "Number of Tweets",
  col = c("skyblue", "salmon", "lightgreen", "orange"),
  las = 2,
  cex.names = 0.65,
  legend.text = TRUE,
  args.legend = list(
    x = "topright",
    bty = "n",
    cex = 0.7,
    inset = 0.02
  )
)
mtext("Entity", side = 1, line = 6)

# Dominent Sentiment

dominant_sentiment <- apply(
  sentiment_entity_table,
  1,
  function(x) names(which.max(x))
)
dominant_frequency <- apply(
  sentiment_entity_table,
  1,
  max
)
dominant_sentiment_summary <- data.frame(
  Entity = names(dominant_sentiment),
  Dominant_Sentiment = dominant_sentiment,
  Frequency = as.numeric(dominant_frequency)
)

print(dominant_sentiment_summary)

# Correlation Analysis 

numeric_columns <- names(training_raw)[
  sapply(training_raw, is.numeric)
]
print(numeric_columns)
cat(
  "Number of Numerical Columns:",
  length(numeric_columns),
  "\n"
)

# Skewness value
tweet_lengths <- nchar(training_raw$Tweet_Text)

tweet_lengths <- nchar(trimws(as.character(training_raw$Tweet_Text)))

tweet_lengths <- tweet_lengths[
  !is.na(training_raw$Tweet_Text) &
    trimws(as.character(training_raw$Tweet_Text)) != ""
]

n <- length(tweet_lengths)

skewness_value <- (n / ((n - 1) * (n - 2))) *
  sum(((tweet_lengths - mean(tweet_lengths)) / sd(tweet_lengths))^3)

cat("Skewness:", skewness_value, "\n")

# ====================================================================================================
# Prepossessing Implementation
# ====================================================================================================

# creating cleaned dataset
training_cleaned <- training_raw
cat("Original Dataset Rows:", nrow(training_raw), "\n")
cat("Working Dataset Rows:", nrow(training_cleaned), "\n")

# ------------------------------------------------------------------------------
# Remove rows with missing values or white space only
# ------------------------------------------------------------------------------

problematic_text_rows <- is.na(training_cleaned$Tweet_Text) |
  trimws(training_cleaned$Tweet_Text) == ""

training_cleaned <- training_cleaned[!problematic_text_rows, ]

cat("Total rows in dataset: ", nrow(training_raw), "\n")
cat("Problematic rows: ", sum(problematic_text_rows), "\n")
cat("Rows after removing missing and blank texts: ", nrow(training_cleaned), "\n")
cat("Remaining missing texts: ", sum(is.na(training_cleaned$Tweet_Text)), "\n")
cat("Remaining blank texts: ", sum(trimws(training_cleaned$Tweet_Text) == ""), "\n")

after_missing_summary <- data.frame(
  Column = names(training_cleaned),
  Missing_Count = sapply(training_cleaned, function(x) sum(is.na(x)))
)

barplot(
  after_missing_summary$Missing_Count,
  names.arg = after_missing_summary$Column,
  main = "Missing Values After Removal",
  xlab = "Columns",
  ylab = "Number of Missing Values",
  col = "lightgreen",
  las = 1,
  ylim = c(0, 1)
)


# ------------------------------------------------------------------------------
# Remove duplicate rows (all 4 columns duplicate)
# ------------------------------------------------------------------------------

duplicate_count_before <- sum(duplicated(training_cleaned))
unique_count_before <- nrow(unique(training_cleaned))

barplot(
  c(
    Unique = unique_count_before,
    Duplicates = duplicate_count_before
  ),
  main = "Duplicate Records",
  xlab = "Record Type",
  ylab = "Number of Records",
  col = c("skyblue", "salmon"),
  ylim = c(0, nrow(training_cleaned) * 1.1)
)

cat("Total rows before removing duplicates: ", nrow(training_cleaned), "\n")
cat("Duplicate rows found: ", duplicate_count_before, "\n")

training_cleaned <- training_cleaned[!duplicated(training_cleaned), ]

duplicate_count_after <- sum(duplicated(training_cleaned))
unique_count_after <- nrow(unique(training_cleaned))

barplot(
  c(
    Unique = unique_count_after,
    Duplicates = duplicate_count_after
  ),
  main = "Duplicate Records After Removal",
  xlab = "Record Type",
  ylab = "Number of Records",
  col = c("skyblue", "salmon"),
  ylim = c(0, nrow(training_cleaned) * 1.1)
)

cat("Remaining rows after removing dupplicates: ", nrow(training_cleaned), "\n")
cat("Remaining complete duplicates: ", sum(duplicated(training_cleaned)), "\n")

#-------------------------------------------------------------------------------
# URL, Mentions, and Hash-Tag cleaning
# ------------------------------------------------------------------------------

# URL -> changing to "URL"
training_cleaned$Tweet_Text <- gsub(
  "https?://[^[:space:]]+|www\\.[^[[:space:]]*[^[:space:]]+",
  "URL",
  training_cleaned$Tweet_Text,
  ignore.case = TRUE
)

cat("Remaining URLs: ",
    sum(grepl("https?://|www\\.",
              training_cleaned$Tweet_Text,
              ignore.case = TRUE)), "\n")

remaining_urls <- training_cleaned$Tweet_Text[
  grepl("https?://|www\\.",
        training_cleaned$Tweet_Text,
        ignore.case = TRUE)
]

print(remaining_urls)

training_cleaned$Tweet_Text <- gsub(
  "www\\.[[:space:]]*store\\.playstation\\.com/?",
  "URL",
  training_cleaned$Tweet_Text,
  ignore.case = TRUE
)

# Mentions -> changing to "USER"
training_cleaned$Tweet_Text <- gsub(
  "@[A-Za-z0-9_]+", "USER",
  training_cleaned$Tweet_Text
)

cat("Remaining Mentions: ",
    sum(grepl("@[A-Za-z0-9_]+",
              training_cleaned$Tweet_Text)), "\n")

remaining_mentions <- training_cleaned$Tweet_Text[
  grepl("@[A-Za-z0-9_]+",
        training_cleaned$Tweet_Text)
]

print(remaining_mentions)

training_cleaned$Tweet_Text <- gsub(
  "@", "",
  training_cleaned$Tweet_Text,
  fixed = TRUE
)

# Hash-tag -> removing '#' and keeping words only
training_cleaned$Tweet_Text <- gsub (
  "#", "",
  training_cleaned$Tweet_Text,
  fixed = TRUE
)
cat ("Remaining Hash-Tags: ", sum(grepl("#", training_cleaned$Tweet_Text)), "\n")

# Lowercase conversion
training_cleaned$Tweet_Text <- tolower(
  training_cleaned$Tweet_Text
)

head(training_cleaned$Tweet_Text, 1)

# Remove <unk> tokens
training_cleaned$Tweet_Text <- gsub(
  "<unk>", "",
  training_cleaned$Tweet_Text,
  fixed = TRUE
)
cat(
  "Remaining <unk> Tokens:",
  sum(grepl("<unk>", training_cleaned$Tweet_Text, fixed = TRUE)),
  "\n"
)

# extra space removal
training_cleaned$Tweet_Text <- gsub(
  "[[:space:]]+",
  " ",
  training_cleaned$Tweet_Text
)
training_cleaned$Tweet_Text <- trimws(
  training_cleaned$Tweet_Text
)
cat(
  "Remaining Extra Whitespace:",
  sum(grepl("  ", training_cleaned$Tweet_Text)),
  "\n"
)
cat(
  "Remaining Leading/Trailing Whitespace:",
  sum(training_cleaned$Tweet_Text != trimws(training_cleaned$Tweet_Text)),
  "\n"
)

cleaned_tweets <- training_cleaned$Tweet_Text

url_count_after <- sum(grepl(
  "https?://|www\\.",
  cleaned_tweets,
  ignore.case = TRUE
))

mention_count_after <- sum(grepl(
  "@[A-Za-z0-9_]+",
  cleaned_tweets
))

hashtag_count_after <- sum(grepl(
  "#",
  cleaned_tweets,
  fixed = TRUE
))

special_char_count_after <- sum(grepl(
  "[^A-Za-z0-9[:space:]]",
  cleaned_tweets
))

unknown_token_count_after <- sum(grepl(
  "<unk>",
  cleaned_tweets,
  fixed = TRUE
))

noise_counts_after <- c(
  URL = url_count_after,
  Mentions = mention_count_after,
  Hashtags = hashtag_count_after,
  Unknown_Tokens = unknown_token_count_after
)

barplot(
  noise_counts_after,
  main = "Noise Characteristics After Removal",
  xlab = "",
  ylab = "Number of Tweets",
  col = c("skyblue", "green", "orange", "purple"),
  las = 2
)
mtext("Noise Type", side = 1, line = 6)

# ------------------------------------------------------------------------------
# Handling Outliers
# ------------------------------------------------------------------------------
tweet_lengths <- nchar(valid_tweets)

Q1 <- quantile(tweet_lengths, 0.25)
Q3 <- quantile(tweet_lengths, 0.75)
IQR_value <- IQR(tweet_lengths)

lower_limit <- Q1 - 1.5 * IQR_value
upper_limit <- Q3 + 1.5 * IQR_value

outlier_count <- sum(
  tweet_lengths < lower_limit |
    tweet_lengths > upper_limit
)
cat("IQR:", IQR_value, "\n")
cat("Lower Limit:", lower_limit, "\n")
cat("Upper Limit:", upper_limit, "\n")
cat("Outlier Count:", outlier_count, "\n")

# ------------------------------------------------------------------------------\
# Invalid Values
# ------------------------------------------------------------------------------
expected_sentiments <- c(
  "Positive", "Negative", "Neutral", "Irrelevant"
)

invalid_sentiments <- training_raw$Sentiment[
  !training_raw$Sentiment %in% expected_sentiments
]

sum(is.na(training_raw$Entity))
sum(trimws(training_raw$Entity) == "", na.rm = TRUE)

sum(is.na(training_raw$Tweet_ID))
sum(training_raw$Tweet_ID <= 0, na.rm = TRUE)
sum(training_raw$Tweet_ID != floor(training_raw$Tweet_ID),
    na.rm = TRUE)

cat("Number of Invalid Sentiments:",
    length(invalid_sentiments), "\n")

cat("Missing Entity Values:",
    sum(is.na(training_raw$Entity)), "\n")

cat("Blank Entity Values:",
    sum(trimws(training_raw$Entity) == "", na.rm = TRUE), "\n")

cat("Missing Tweet_ID Values:",
    sum(is.na(training_raw$Tweet_ID)), "\n")

cat("Non-positive Tweet_ID Values:",
    sum(training_raw$Tweet_ID <= 0, na.rm = TRUE), "\n")

cat("Non-integer Tweet_ID Values:",
    sum(training_raw$Tweet_ID != floor(training_raw$Tweet_ID),
        na.rm = TRUE), "\n")

# Final Check
cat("Final Dataset Rows:", nrow(training_cleaned), "\n")

cat("Missing Tweet Text:",
    sum(is.na(training_cleaned$Tweet_Text)), "\n")

cat("Blank Tweet Text:",
    sum(trimws(training_cleaned$Tweet_Text) == "", na.rm = TRUE), "\n")

cat("Complete Duplicate Rows:",
    sum(duplicated(training_cleaned)), "\n")

cat ("Remaining URLs: ", sum(grepl("https?://|www\\.", 
                                   training_cleaned$Tweet_Text,
                                   ignore.case = TRUE)), "\n")

cat("Remaining Mentions:",
    sum(grepl("@[A-Za-z0-9_]+", training_cleaned$Tweet_Text)), "\n")

cat("Remaining Hashtags:",
    sum(grepl("#", training_cleaned$Tweet_Text, fixed = TRUE)), "\n")

cat("Remaining <unk> Tokens:",
    sum(grepl("<unk>", training_cleaned$Tweet_Text, fixed = TRUE)), "\n")

# found blank rows and duplicate rows removal

blank_rows <- is.na(training_cleaned$Tweet_Text) | 
  trimws(training_cleaned$Tweet_Text) == ""
cat("New Blank Rows Found:", sum(blank_rows), "\n")

training_cleaned <- training_cleaned[!blank_rows, ]
cat("Rows After Removing Blank Text:", nrow(training_cleaned), "\n")
cat("Remaining Blank Rows:", sum(trimws(training_cleaned$Tweet_Text) == ""), "\n")

duplicate_before <- sum(duplicated(training_cleaned))

training_cleaned <- training_cleaned[!duplicated(training_cleaned), ]

cat("Duplicate row found: ", duplicate_before, "\n")
cat("Remaining rows after removing dupplicates: ", nrow(training_cleaned), "\n")
cat("Remaining complete duplicates: ", sum(duplicated(training_cleaned)), "\n")

# Checking again
cat("Final Dataset Rows:", nrow(training_cleaned), "\n")

cat("Missing Tweet Text:",
    sum(is.na(training_cleaned$Tweet_Text)), "\n")

cat("Blank Tweet Text:",
    sum(trimws(training_cleaned$Tweet_Text) == "", na.rm = TRUE), "\n")

cat("Complete Duplicate Rows:",
    sum(duplicated(training_cleaned)), "\n")

cat("Remaining Mentions:",
    sum(grepl("@[A-Za-z0-9_]+", training_cleaned$Tweet_Text)), "\n")

cat("Remaining Hashtags:",
    sum(grepl("#", training_cleaned$Tweet_Text, fixed = TRUE)), "\n")

cat("Remaining <unk> Tokens:",
    sum(grepl("<unk>", training_cleaned$Tweet_Text, fixed = TRUE)), "\n")

cat("Remaining URLs: ",
    sum(grepl("https?://|www\\.", training_cleaned$Tweet_Text, ignore.case = TRUE)), "\n")


# Creating cleaned data csv
write.csv(
  training_cleaned,
  "Output/Cleaned_Data/twitter_training_cleaned.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)
cat("Saved rows:", nrow(training_cleaned), "\n")

check_df <- read.csv(
  "Output/Cleaned_Data/twitter_training_cleaned.csv",
  stringsAsFactors = FALSE,
  fileEncoding = "UTF-8"
)

dim(check_df)
names(check_df)
table(check_df$Sentiment)
sum(is.na(check_df$Tweet_Text))
sum(trimws(check_df$Tweet_Text) == "", na.rm = TRUE)
sum(duplicated(check_df))


# ==========================================================================================
# Training and Testing Distribution
# ==========================================================================================

# ------------------------------------------------------------------------------
# 80:20 Stratified split
# ------------------------------------------------------------------------------

set.seed (123)

train_rows <- unlist(
  lapply(
    split(seq_len(nrow(check_df)), check_df$Sentiment),
    function(idx) sample(idx, size = round(length(idx) * 0.8))
  )
)

train_set <- check_df[sort(train_rows), ]
test_set <- check_df[-train_rows, ]

cat("Total Rows: ", nrow(check_df), "\n")
cat("Training Rows: ", nrow(train_set), "\n")
cat("Testing Rows: ", nrow(test_set), "\n")

cat("\nTraining Sentitment Distribution: \n")
print(table(train_set$Sentiment))
cat("\nTesting Sentitment Distribution: \n")
print(table(test_set$Sentiment))

train_test_counts <- rbind(
  Training = table(train_set$Sentiment),
  Testing = table(test_set$Sentiment)
)

barplot(
  t(train_test_counts),
  beside = TRUE,
  main = "Training and Testing Class Distribution",
  xlab = "Sentiment Class",
  ylab = "Number of Tweets",
  col = c("skyblue", "orange", "lightgreen", "magenta"),
  legend.text = TRUE,
  args.legend = list(
    title = "Dataset",
    x = "topright"
  )
)

# Training Dataset Undersampling
set.seed(123)

training_counts <- table(train_set$Sentiment)
target_count <- min(training_counts)

balanced_train_rows <- unlist(
  lapply(
    split(seq_len(nrow(train_set)), train_set$Sentiment),
    function(idx) sample(idx, size = target_count)
  )
)

train_balanced <- train_set[sort(balanced_train_rows), ]

cat("Before Undersampling:\n")
print(table(train_set$Sentiment))

cat("\nAfter Undersampling: \n")
print(table(train_balanced$Sentiment))

cat("\nBalanced Training Rows: ", nrow(train_balanced), "\n")
cat("Testing Rows: ", nrow(test_set), "\n")

write.csv(
  train_balanced,
  "Output/Cleaned_Data/train_set_balanced.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  test_set,
  "Output/Cleaned_Data/test_set.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# Barchart Before and After Undersampling
before_counts <- table(train_set$Sentiment)

barplot(
  before_counts,
  main = "Training Data Distribution Before Undersampling",
  xlab = "Sentiment Class",
  ylab = "Number of Tweets",
  col = "skyblue",
  ylim = c(0, 19000),
  las = 1
)

after_counts <- table(train_balanced$Sentiment)

barplot(
  after_counts,
  main = "Training Data Distribution After Undersampling",
  xlab = "Sentiment Class",
  ylab = "Number of Tweets",
  col = "orange",
  ylim = c(0, 12000),
  las = 1
)

