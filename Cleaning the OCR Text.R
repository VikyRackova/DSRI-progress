set.seed(123)
n_sub <- sample(200:300, 1)
rows <- sample(1:nrow(fullLexisNexis), n_sub)
Subsample <- fullLexisNexis[rows, ]

write.csv(Subsample, "articles_sample.csv", row.names = FALSE)

rm(list=ls())
library(httr2)
library(jsonlite)
library(dplyr)
library(purrr)
library(tibble)
library(stringr)
library(hunspell)
library(tidyr)

api_key <- Sys.getenv("OPENAI_API_KEY")

# remove all the weird symbol chunks
CleanPunctuationChunks <- function(text) {
  text %>%
    str_replace_all("[^[:alnum:]]{3,}", " ") %>%  # remove 3+ punctuation marks in a row
    str_squish()
}

Gale_cleaned <- Gale_raw_sample |>
  mutate(
    CleanPunctuation = CleanPunctuationChunks(OCR_Text)
  )

# correct some punctuation mistakes and remove extra white spaces
RuleCleanOCR <- function(text) {
  text |>
    str_replace_all("\\s+", " ") |>                 # replaces any run of whitespace with a single space
    str_replace_all(",{2,}", ",") |>             # fixes repeated commas or comma clusters (,,, to ,)
    str_replace_all("\\.\\s*,", ". ") |>            # fixes punctuation sequences like (,., to .)
    str_replace_all(",(?=\\S)", ", ") |>            # ensure space after comma
    str_replace_all("(?<=[a-z])- (?=[a-z])", "") |> # removes broken hyphenation inside words
    str_replace_all("(?<=[a-z])\\.(?=[A-Z])", ". ") |> # fixes cases where a period is present but OCR forgot the space after it
    str_trim()                                         # removes extra spaces at the beginning and end of the text.
}

Gale_cleaned2 <- Gale_cleaned |>
  mutate(Cleaned_Text_RuleBased = vapply(CleanPunctuation, RuleCleanOCR, character(1)))

# count words (or collections of letters for now) 
CountWords <- function(text) {
  words <- str_extract_all(tolower(text), "\\b[a-z]+\\b")[[1]]
  length(words)
}

# remove all the articles with only 10 or less words
Gale_cleaned2 <- Gale_cleaned2 %>%
  mutate(n_words = vapply(Cleaned_Text_RuleBased, CountWords, integer(1)))

Gale_cleaned3 <- Gale_cleaned2 %>%
  filter(n_words > 45)%>%
  drop_na()

short <- Gale_cleaned2%>%
  filter(n_words <45)%>%
  select(Date, Cleaned_Text_RuleBased,n_words)%>%
  filter(str_detect(Cleaned_Text_RuleBased, "Budget"))
# if I do the above around 84 articles that are deleted use the word budget however they are not strictly informative since they are very short, 107 thousand are in total deleted

# try to clean noisy inside words such as fSPECIAL,_J
# Remove punctuation inside words
CleanInternalNoise <- function(text) {
str_replace_all(text, "(?<=[A-Za-z])[,_-]+(?=[A-Za-z])", "")
}

# Strip leading/trailing junk
CleanTokenEdges <- function(word) {
  word <- tolower(word)
  word <- str_replace_all(word, "^[^a-z]+|[^a-z]+$", "")
  word
}

# Try dictionary correction
CorrectWeirdToken <- function(word) {
  
  word_clean <- CleanTokenEdges(word)
  
  if (hunspell::hunspell_check(word_clean)) {
    return(word_clean)
  }
  
  suggestions <- hunspell::hunspell_suggest(word_clean)[[1]]
  
  if (length(suggestions) > 0) {
    return(suggestions[1])
  }
  
  return(word)
}

CorrectWeirdTokensInText <- function(text) {
  
  tokens <- str_split(text, "\\s+")[[1]]
  
  tokens_corrected <- vapply(tokens, CorrectWeirdToken, character(1))
  
  paste(tokens_corrected, collapse = " ")
}

# try to correct the words that use numbers instead of letter inside incorrectly
OcrSubstitutions <- c(
  "0" = "o",
  "1" = "l",
  "3" = "e",
  "4" = "a",
  "5" = "s",
  "6" = "o",
  "7" = "t",
  "8" = "b",
  "9" = "g"
)

CorrectMixedToken <- function(word) {
  
  corrected <- str_replace_all(tolower(word), OcrSubstitutions)
  
  if (hunspell::hunspell_check(corrected)) {
    return(corrected)
  }
  
  suggestions <- hunspell::hunspell_suggest(corrected)[[1]]
  
  if (length(suggestions) > 0) {
    return(suggestions[1])
  }
  
  return(word)
}

# Apply only to mixed letter-number tokens
CorrectMixedTokensInText <- function(text) {
  str_replace_all(
    text,
    "\\b(?=[A-Za-z0-9]*[A-Za-z])(?=[A-Za-z0-9]*[0-9])[A-Za-z0-9]+\\b",
    function(x) CorrectMixedToken(x)
  )
}



Gale_cleaned4 <- Gale_cleaned3 %>%
  mutate(Cleaned_Text_NoiseCorrected=vapply(Cleaned_Text_RuleBased,CorrectWeirdTokensInText,character(1)))%>%
  mutate(Cleaned_Text_MixedCorrected = vapply(Cleaned_Text_NoiseCorrected,CorrectMixedTokensInText,character(1)))




# identify which articles critically need llm cleanining
InvalidWordRatio <- function(text) {
  #Extract all words consisting only of letters
  words <- str_extract_all(tolower(text), "\\b[a-z]+\\b")[[1]]
  #Remove very short words
  words <- words[nchar(words) > 2]
  # If no words remain, treat text as fully invalid
  if (length(words) == 0) return(1)
  # Returns TRUE for valid English words, FALSE otherwise
  is_valid <- hunspell_check(words)
  
  invalid_ratio <- mean(!is_valid)
  return(invalid_ratio)
}

TextQualityMetrics <- function(text) {
  # Extract all words (same logic as above)
  words <- str_extract_all(tolower(text), "\\b[a-z]+\\b")[[1]]
  # Keep only meaningful words (length > 2)
  words_long <- words[nchar(words) > 2]
  # Used to detect very short or broken articles
  n_words <- length(words_long)
  # High value = many OCR errors / misspellings
  invalid_ratio <- InvalidWordRatio(text)
  # Detect “glued words” (e.g: "tweeloadingcarmakersinBritain")
  n_glued_words <- str_count(text, "\\b[A-Za-z]{18,}\\b")
  # mix letters with symbols inside
  n_weird_tokens <- str_count(text, "\\b[A-Za-z]*[^A-Za-z\\s]+[A-Za-z]+\\b")
  # Detect mixed letter-number tokens (like budg3t, f6ur)
  n_mixed_letter_number <- str_count(text, "\\b(?=[A-Za-z0-9]*[A-Za-z])(?=[A-Za-z0-9]*[0-9])[A-Za-z0-9]+\\b")
  # Count very short word fragments
  n_short_fragments <- str_count(text, "\\b[A-Za-z]{1,2}\\b")
  # Compute proportion of short fragments
  short_fragment_ratio <- ifelse(length(words) == 0, 1, n_short_fragments / length(words))
  
  data.frame(
    n_words = n_words,
    invalid_ratio = invalid_ratio,
    n_glued_words = n_glued_words,
    n_weird_tokens  = n_weird_tokens,
    n_mixed_letter_number = n_mixed_letter_number,
    n_short_fragments = n_short_fragments,
    short_fragment_ratio = short_fragment_ratio
  )
}

QualityMetrics <- bind_rows(
  lapply(Gale_cleaned4$Cleaned_Text_MixedCorrected, TextQualityMetrics)
)

Gale_quality <- bind_cols(Gale_cleaned4, QualityMetrics)




goodenough <- Gale_quality%>%
  filter(invalid_ratio<=0.05)

Gale_quality <- Gale_quality %>%
  mutate(
    Needs_LLM = invalid_ratio > 0.30 |
      n_glued_words >= 2 |
      n_mixed_letter_number >= 3 |
      short_fragment_ratio > 0.25 |
      n_words < 30
  )