# Load necessary libraries
library(rvest)
library(dplyr)
library(stringr)
library(tm)
library(SnowballC)
library(textstem)
library(tidytext)
library(hunspell)

# Set working directory
setwd("D:/vercity/Class12/INTRODUCTION TO DATA SCIENCE [A]/MID/Project")

# Web scraping
url <- "https://www.kippy.cloud/post/ways-technology-supercharges-strategic-decision-making"
webpage <- read_html(url)

text_data <- webpage %>%
  html_nodes("p") %>%
  html_text()

text_data <- paste(text_data, collapse = " ")

# Text cleaning function
clean_text <- function(text) {
  text <- tolower(text)
  text <- str_replace_all(text, "[^[:alnum:][:space:]]", "")
  text <- str_squish(text)
  return(text)
}

cleaned_text <- clean_text(text_data)

# Tokenization
tokens <- unlist(str_split(cleaned_text, "\\s+"))

# Stop words removal
data("stop_words")
tokens_no_stop <- tokens[!tokens %in% stop_words$word]

# Stemming
stemmed_tokens <- wordStem(tokens_no_stop)

# Lemmatization
lemmatized_tokens <- textstem::lemmatize_words(stemmed_tokens)

# Handling contractions
handle_contractions <- function(text) {
  text <- str_replace_all(text, "can't", "cannot")
  text <- str_replace_all(text, "won't", "will not")
  text <- str_replace_all(text, "it's", "it is")
  text <- str_replace_all(text, "I'm", "I am")
  return(text)
}

cleaned_text_with_contractions <- handle_contractions(cleaned_text)

# Handling emojis
cleaned_text_no_emojis <- str_replace_all(cleaned_text_with_contractions, "[\U0001F600-\U0001F64F]", "")

# Spell checking
corrected_tokens <- tokens[hunspell::hunspell_check(tokens)]

# Combining final results into a data frame
final_data <- data.frame(
  Step = c("Text Cleaning", "Tokenization", "Stop Words Removal", 
           "Stemming", "Lemmatization", "Handling Contractions", 
           "Handling Emojis", "Spell Checking"),
  Result = c(cleaned_text, 
             paste(tokens, collapse = " "), 
             paste(tokens_no_stop, collapse = " "), 
             paste(stemmed_tokens, collapse = " "), 
             paste(lemmatized_tokens, collapse = " "), 
             cleaned_text_with_contractions, 
             cleaned_text_no_emojis, 
             paste(corrected_tokens, collapse = " "))
)

# Pivoting the data to create a table-like structure
final_table <- data.frame(t(final_data$Result))
colnames(final_table) <- final_data$Step

# Save final table-like data to CSV
write.csv(final_table, "project.csv", row.names = FALSE)

# Print confirmation message
print("All steps saved successfully in project.csv!")
