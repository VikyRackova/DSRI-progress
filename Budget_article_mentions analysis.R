library(data.table)
library(stringr)
library(quanteda)
library(dplyr)
library(tidyr)
library(readxl)
library(stringi)
library(pdftools)
library(lubridate)
library(zoo)
library(fuzzyjoin)
library(purrr)
library(readr)
library(modelsummary)

####################################################################################################################
# Functions to use:
# lowercase and remove punct/symbols by turning to space
clean_for_tokens <- function(x) {
  x %>%
    str_to_lower() %>%
    str_replace_all("[^a-z\\s]", " ") %>%  # replace punctuation/symbols with space
    str_squish()
}

# Extract surname (last token after cleaning)
get_surname <- function(fullname) {
  cleaned <- clean_for_tokens(fullname)
  str_extract(cleaned, "[a-z]+$")
}

make_patterns <- function(fullname) {
  full_clean <- clean_for_tokens(fullname)
  
  # if clean_for_tokens() returns multiple tokens/strings, collapse to one name string
  full_clean_1 <- paste(full_clean, collapse = " ")
  
  surname <- get_surname(fullname)
  
  female_names <- c("margaret thatcher", "theresa may", "liz truss", "rachel reeves")
  title <- if (full_clean_1 %in% female_names) "mrs" else "mr"
  
  poss_tokens <- paste(surname, "s")  # matches tokenized possessive (e.g., "brown's" -> "brown s")
  
  unique(c(
    full_clean_1,            # "gordon brown"
    paste(title, surname),   # "mr brown" / "mrs thatcher"
    poss_tokens              # "brown s"
  ))
}

extract_date <- function(header_line) {
  date_str <- str_match(
    header_line,
    "(\\d{1,2}(?:st|nd|rd|th)?\\s+[A-Za-z]+\\s+\\d{4})$"
  )[, 2]
  
  date_str_clean <- str_replace_all(date_str, "(\\d)(st|nd|rd|th)", "\\1")
  suppressWarnings(dmy(date_str_clean))
}

extract_type <- function(header_line) {
  rest <- str_remove(header_line, "^\\d{4}(?:\\s*\\([A-Za-z]\\))?\\s*:?[[:space:]]*")
  type_raw <- str_remove(
    rest,
    "\\s*\\d{1,2}(?:st|nd|rd|th)?\\s+[A-Za-z]+\\s+\\d{4}$"
  )
  type_raw |>
    str_replace_all(":", " ") |>
    str_squish() |>
    str_to_lower()
}

extract_field <- function(text, pattern, fallback = NA_character_) {
  out <- str_match(text, pattern)[, 2]
  if (is.na(out) || out == "") fallback else str_squish(out)
}

#################################################################################################################


reversals <- suppressWarnings(read_excel(
  "CloyneNarrativeDataset.xlsx",
  sheet = "TaxData")) %>%
  filter(Excluded == "0", is.na(Date))

#########################################################################################################################
# process the cloyne dataset --> aggregate the tax changes - this is based on the budget date - mostly mathces the announcement date
cloynetaxes_budgetdate <- suppressWarnings(read_excel(
  "CloyneNarrativeDataset.xlsx",
  sheet = "TaxData")) %>%
  filter(Excluded == "0", !is.na(Date)) %>%  # Keep only rows that are not excluded (Excluded == "0") and have a valid budget date
  mutate( # Parse the AnnouncementDate column, which mixes two formats:
    AnnouncementDate = case_when(
      str_detect(AnnouncementDate, "^[0-9]+$") ~ # If the value is a raw Excel serial number (all digits), convert it to a date
        as.Date(as.numeric(AnnouncementDate), origin = "1899-12-30"), # Otherwise, parse it as a month-day-year string (e.g. "03/15/1980")
      TRUE ~ suppressWarnings(lubridate::mdy(AnnouncementDate)) 
    )
  ) %>%
  select(Date, AnnouncementDate, ImplementationDate, TaxData) %>%
  group_by(Date) %>%
  summarise(Taxchange = sum(TaxData, na.rm = TRUE))

# Check how many changes have different budget and announcement date
changes_in_different_time_points<- read_excel(
  "CloyneNarrativeDataset.xlsx",
  sheet = "TaxData")%>%
  filter(Excluded == "0") %>%
  mutate(
    AnnouncementDate = case_when(
      str_detect(AnnouncementDate, "^[0-9]+$") ~
        as.Date(as.numeric(AnnouncementDate), origin = "1899-12-30"),
      TRUE ~ suppressWarnings(lubridate::mdy(AnnouncementDate))
    )
  )%>%
  select(Date,AnnouncementDate,ImplementationDate,`Description (as reported in FSBR)`,TaxData)%>%
  mutate(samedates= AnnouncementDate==Date)%>%
  filter(samedates==FALSE)%>%
  mutate(
    Date = as.Date(Date),
    datediff = as.integer(Date - AnnouncementDate))%>%
  filter(datediff>=62)%>%
  filter(TaxData>=abs(100)) 
# there are 186 tax changes out of 2462 that have different budget and announcement date difference
# 109 of those have difference larger than 2 months
# 32 have effect larger than 100
# 4 of the reported values are reversals 

  

# create real tax change series using announcement dates
cloynetaxes_budgetdate$YearQuarter <- as.yearqtr(cloynetaxes_budgetdate$Date)
cloynegdp<- read_excel("CloyneNarrativeDataset.xlsx", sheet = "Nominal GDP")%>%
  select(YearQuarter, NominalGDP)
cloynegdp$YearQuarter <- as.yearqtr(cloynegdp$YearQuarter)
cloyne<- left_join(cloynetaxes_budgetdate,cloynegdp, by = "YearQuarter")%>%
  mutate(
    Totaleffect = case_when(
      is.na(Taxchange) ~ NA_real_,                 # keep missing if no tax info
      Taxchange == 0 ~ 0,                          # enforce 0 stays 0
      is.na(NominalGDP) ~ NA_real_,               # missing GDP → NA
      NominalGDP == 0 ~ NA_real_,                 # avoid Inf
      TRUE ~ 100 * Taxchange / NominalGDP
    )
  )

#########################################################################################################################
# Load the cloyne pdf and extract the names, load the dataset of collected budget dates and names after 2009
namesafter2009<- read_xlsx("Taxchangesafter2009.xlsx")
pdf_path <- "CloyneTaxLegislationUK_NarrativeDataset.pdf"
txt_pages <- pdf_text(pdf_path)
lines <- txt_pages |>
  paste(collapse = "\n") |>
  str_split("\n", simplify = FALSE) |>
  unlist()
lines <- lines |>
  str_replace_all("\u00A0", " ") |>
  str_replace_all("[\u2000-\u200B]", " ") |>  
  str_replace_all("[:;]\\s*", function(x) x) |>
  str_replace_all("(?<=\\d)(st|nd|rd|th)(?=[A-Z])", "\\1 ") |>  
  str_replace_all("(?<=[a-zA-Z])(?=\\d{4}$)", " ") |>           
  str_replace_all("\\s+", " ") |>
  str_trim()
lines <- lines[lines != ""]
header_pattern <- paste0(
  "^","\\d{4}","(?:\\s*\\([A-Za-z]\\))?","\\s*:?","\\s*",".*?","\\b",
  "\\d{1,2}(?:st|nd|rd|th)?","\\s+","[A-Za-z]+","\\s+","\\d{4}","$")
is_header <- str_detect(lines, header_pattern)
header_idx <- which(is_header)
if (length(header_idx) == 0) {
  stop("No headers detected. Inspect `lines` and adjust `header_pattern`.")
}
block_starts <- header_idx
block_ends   <- c(header_idx[-1] - 1, length(lines))
budget_blocks <- map2(block_starts, block_ends, ~ lines[.x:.y])
result <- map_dfr(budget_blocks, function(block) {
  header_line <- block[1]
  first_part <- paste(block[1:min(length(block), 6)], collapse = " ")
  whole_block <- paste(block, collapse = " ")
  budget_date <- extract_date(header_line)
  announcement_type <- extract_type(header_line)
  chancellor <- extract_field(
    first_part,
    "Chancellor\\s*:\\s*([^;]+?)(?=\\s*;\\s*Prime Minister\\s*:|\\s*Prime Minister\\s*:|\\s*Context\\b|$)")
  if (is.na(chancellor)) {
    chancellor <- extract_field(
      whole_block,
      "Chancellor\\s*:\\s*([^;]+?)(?=\\s*;\\s*Prime Minister\\s*:|\\s*Prime Minister\\s*:|\\s*Context\\b|$)")}
  prime_minister <- extract_field(
    first_part,
    "Prime Minister\\s*:\\s*([^;\\(]+?)(?=\\s*\\(|\\s*Context\\b|$)")
  if (is.na(prime_minister)) {
    prime_minister <- extract_field(
      whole_block,
      "Prime Minister\\s*:\\s*([^;\\(]+?)(?=\\s*\\(|\\s*Context\\b|$)")}
  pm_party <- extract_field(
    first_part,
    "Prime Minister\\s*:\\s*[^\\(]+\\(([^\\)]+)\\)")
  if (is.na(pm_party)) {
    pm_party <- extract_field(
      whole_block,
      "Prime Minister\\s*:\\s*[^\\(]+\\(([^\\)]+)\\)")}
  if (is.na(announcement_type) || announcement_type == "") {
    announcement_type <- "budget"}
  tibble(
    AnnouncementType = announcement_type,
    BudgetDate = budget_date,
    Chancellor = chancellor,
    PrimeMinister = prime_minister,
    PMParty = pm_party
  )
})

out <- result |>
  mutate(
    AnnouncementType = str_to_title(AnnouncementType),
    Chancellor = str_squish(Chancellor),
    PrimeMinister = str_squish(PrimeMinister),
    PMParty = str_squish(PMParty)
  ) |>
  distinct()

BudgetDf <- bind_rows(out,namesafter2009)%>%
  drop_na()

budgets<- BudgetDf%>%
  select(AnnouncementType,BudgetDate)%>% 
  mutate(Date = as.Date(BudgetDate))%>%
  filter((Date>="1950-01-01"))
budgeteffects<- left_join(cloyne, budgets,by ="Date")
budgeteffects <- left_join(
  cloyne, budgets,
  by = c("Date"))%>%
  group_by(across(all_of(names(cloyne)))) %>%
  slice_min(BudgetDate, with_ties = FALSE) %>%
  ungroup()%>%
  group_by(BudgetDate)%>%
  summarise(Effect = sum(Totaleffect))%>%
  drop_na() # this drops the reversals




# Layer 1 
pattern_budget <-  "\\bbudget\\b" # "\\bthe budget\\b"

# ---------- build name variants from BudgetDf ----------
names_vec <- BudgetDf %>%
  select(Chancellor, PrimeMinister) %>%
  pivot_longer(cols = everything(), values_to = "Name") %>%
  filter(!is.na(Name), str_squish(Name) != "") %>%
  distinct(Name) %>%
  pull(Name)

terms <- unique(unlist(lapply(names_vec, make_patterns)))

# Layer 2 vocabulary 
layer2_terms <- clean_for_tokens(c(
  "chancellor","chancellor s","tax","taxation","taxes",
  "red book","finance bill"))
layer2_all <- unique(c(layer2_terms, terms))


#nonbudget<- budget_articles[Budget_word == FALSE]
#budgetwordsincluded<-budget_articles[Budget_word == TRUE]%>%
# filter(str_detect(Date, "20"))%>%
#filter(str_detect(Subject, "TAX"))
#overlap <- inner_join(budgetwordsincluded,budgetdiscussions,by="Text")




ARTICLES<- readRDS("~/Research Assistant Project/Newspaperarticles_full_withpunctuation.RDS")
################################# Create a window around budgets
articles<- ARTICLES
setDT(articles)
setDT(budgeteffects)
# Ensure ArticleID exists
if (!"ArticleID" %in% names(articles)) articles[, ArticleID := .I]
# Parse dates
articles[, Date := as.IDate(Date)]
budgeteffects[, BudgetDate := as.IDate(BudgetDate)]

# Window size
W4 <- 30L
# 1) Create ALL window-days for ALL budgets: BudgetDate x DayDiff (-30..+30)
window <- CJ(BudgetDate = budgeteffects$BudgetDate,
             DayDiff   = -W4:W4,
             unique = TRUE)

window[, Date := BudgetDate + DayDiff]

# 2) Left join articles onto these window-days
#    (This keeps every budget-day even if there are no articles)
setkey(articles, Date)
setkey(window, Date)

window_articles <- articles[window, on = "Date", allow.cartesian = TRUE]
# just a check
window_articles[, .(budgeteffects = uniqueN(BudgetDate),
                    unique_daydiff = uniqueN(DayDiff),
                    min_daydiff = min(DayDiff),
                    max_daydiff = max(DayDiff))]


# classify the articles and sum occurences
window_articles[, Budget_word := stri_detect_regex(Text, pattern_budget)]
set(window_articles, j = "Layer2_hit", value = rep(FALSE, nrow(window_articles)))
idx_budget <- which(window_articles$Budget_word)
if (length(idx_budget) > 0) {
  chunk_size <- 500L
  chunks <- split(layer2_all, ceiling(seq_along(layer2_all) / chunk_size))
  
  for (ch in chunks) {
    remaining <- idx_budget[!window_articles$Layer2_hit[idx_budget]]
    if (length(remaining) == 0) break
    
    pat2 <- paste0("\\b(", paste(ch, collapse = "|"), ")\\b")
    window_articles$Layer2_hit[remaining] <- stri_detect_regex(window_articles$Text[remaining], pat2)
  }
}

# finalize the selection
window_articles[, BudgetDiscussed := Budget_word & Layer2_hit]
budget_articles <- window_articles[BudgetDiscussed == TRUE]
articlesperbudget30daywindow <- budget_articles[, .(N_mentions = .N), by = BudgetDate]
articlesperbudget20daywindow <- budget_articles[abs(DayDiff) <= 20, .(N_mentions = .N), by = BudgetDate]
articlesperbudget10daywindow <- budget_articles[abs(DayDiff) <= 10, .(N_mentions = .N), by = BudgetDate]
articlesperbudget3daywindow <- budget_articles[abs(DayDiff) <= 3, .(N_mentions = .N), by = BudgetDate]
articlesperbudget1daywindow <- window_articles[abs(DayDiff) <= 1 & BudgetDiscussed == TRUE,]

effectandarticlescounts<- left_join(articlesperbudget30daywindow, budgeteffects, by = "BudgetDate")
cor.test(effectandarticlescounts$N_mentions, abs(effectandarticlescounts$Effect), method = "pearson")
# all except for 1 day correlations are significant all at around 30 %

plot(effectandarticlescounts$BudgetDate, effectandarticlescounts$N_mentions, type = "l")
lines(effectandarticlescounts$BudgetDate, effectandarticlescounts$Effect)
library(ggplot2)
ggplot(effectandarticlescounts) +
  geom_line(aes(x = BudgetDate, y = Effect)) + 
  geom_line(aes(x = BudgetDate, y = N_mentions/max(N_mentions), color = "Mentions")) + 
  geom_line(aes(x = BudgetDate, y = abs(Effect)/max(abs(Effect)), color = "Effect"))




#
allbudget_mentions <- articles
allbudget_mentions[, Budget_word := stri_detect_regex(Text, pattern_budget)]
set(allbudget_mentions, j = "Layer2_hit", value = rep(FALSE, nrow(allbudget_mentions)))
idx_budget <- which(allbudget_mentions$Budget_word)
if (length(idx_budget) > 0) {
  chunk_size <- 500L
  chunks <- split(layer2_all, ceiling(seq_along(layer2_all) / chunk_size))
  
  for (ch in chunks) {
    remaining <- idx_budget[!allbudget_mentions$Layer2_hit[idx_budget]]
    if (length(remaining) == 0) break
    
    pat2 <- paste0("\\b(", paste(ch, collapse = "|"), ")\\b")
    allbudget_mentions$Layer2_hit[remaining] <- stri_detect_regex(allbudget_mentions$Text[remaining], pat2)
  }
}
allbudget_mentions[, BudgetDiscussed := Budget_word & Layer2_hit]
allbudget_mentions[, Week := floor_date(Date, unit = "week")]
allbudget_mentions[, Month := floor_date(Date, unit = "month")]

daily_budget_mentions <- allbudget_mentions[, .(N_mentions = sum(BudgetDiscussed, na.rm = TRUE)), by = Date]
weekly_budget_mentions <- allbudget_mentions[, .(N_mentions = sum(BudgetDiscussed, na.rm = TRUE)), by = Week]
monthly_budget_mentions <- allbudget_mentions[, .(N_mentions = sum(BudgetDiscussed, na.rm = TRUE)), by = Month]


sum(daily_budget_mentions$N_mentions)/length(articles$Text)
# fill gaps with 0 (days where no articles appeared)
all_dates <- data.table(Date = seq(min(daily_budget_mentions$Date), max(daily_budget_mentions$Date), by = "day"))
budget_dates <- budgeteffects[, .(BudgetDate)]





all_dates <- data.table(Date = seq(as.IDate("1950-01-02"), as.IDate("2025-12-31"), by = "day"))
################################# Regressions ############################################################
# Total counts
# ── Daily ─────────────────────────────────────────────────────────────────────
daily_budget_mentions <- daily_budget_mentions[all_dates, on = "Date"]
daily_budget_mentions[is.na(N_mentions), N_mentions := 0]
daily_total_articles <- articles[, .(TotalArticles = .N), by = Date]

# Step 2 — for each budget, create lag/lead dummies
Budget_daily_dummies <- all_dates %>%
  left_join(budget_dates %>% mutate(daily_dummy = 1), by = c("Date" = "BudgetDate")) %>%
  replace_na(list(daily_dummy = 0))

# Step 3 — add lag and lead columns (±20 days)
for (i in 1:20) {
  Budget_daily_dummies <- Budget_daily_dummies %>%
    mutate(
      !!paste0("lag", i)  := as.integer(lag(daily_dummy,  i, default = 0)),
      !!paste0("lead", i) := as.integer(lead(daily_dummy, i, default = 0))
    )
}

Budget_daily_dummies <- Budget_daily_dummies %>%
  left_join(daily_budget_mentions, by = "Date") %>%
  mutate(N_mentions = replace_na(N_mentions, 0))

Budget_daily_dummies <- Budget_daily_dummies %>%
  left_join(as.data.frame(daily_total_articles), by = "Date") %>%
  mutate(
    TotalArticles = replace_na(TotalArticles, 0),
    log_mentions = log(N_mentions + 1),
    dlog_mentions = log_mentions - lag(log_mentions),
    mention_share = if_else(TotalArticles > 0, N_mentions / TotalArticles, NA_real_)
  )

# Totals
reg_daily <- lm(N_mentions ~ daily_dummy + 
                  lag1 + lag2 + lag3 + lag4 + lag5 +
                  lag6 + lag7 + lag8 + lag9 + lag10 +
                  lag11 + lag12 + lag13 + lag14 + lag15 +
                  lag16 + lag17 + lag18 + lag19 + lag20 +
                  lead1 + lead2 + lead3 + lead4 + lead5 +
                  lead6 + lead7 + lead8 + lead9 + lead10 +
                  lead11 + lead12 + lead13 + lead14 + lead15 +
                  lead16 + lead17 + lead18 + lead19 + lead20,
                data = Budget_daily_dummies)
summary(reg_daily)

# Growth rate
reg_daily_dlog <- lm(
  dlog_mentions ~ daily_dummy + 
    lag1 + lag2 + lag3 + lag4 + lag5 +
    lag6 + lag7 + lag8 + lag9 + lag10 +
    lag11 + lag12 + lag13 + lag14 + lag15 +
    lag16 + lag17 + lag18 + lag19 + lag20 +
    lead1 + lead2 + lead3 + lead4 + lead5 +
    lead6 + lead7 + lead8 + lead9 + lead10 +
    lead11 + lead12 + lead13 + lead14 + lead15 +
    lead16 + lead17 + lead18 + lead19 + lead20,
  data = Budget_daily_dummies
)

summary(reg_daily_dlog)


# Relative to all articles
reg_daily_share <- lm(
  mention_share ~ daily_dummy + 
    lag1 + lag2 + lag3 + lag4 + lag5 +
    lag6 + lag7 + lag8 + lag9 + lag10 +
    lag11 + lag12 + lag13 + lag14 + lag15 +
    lag16 + lag17 + lag18 + lag19 + lag20 +
    lead1 + lead2 + lead3 + lead4 + lead5 +
    lead6 + lead7 + lead8 + lead9 + lead10 +
    lead11 + lead12 + lead13 + lead14 + lead15 +
    lead16 + lead17 + lead18 + lead19 + lead20,
  data = Budget_daily_dummies
)

summary(reg_daily_share)







# ── Weekly ────────────────────────────────────────────────────────────────────
weekly_total_articles <- articles %>%
  mutate(Week = floor_date(as.Date(Date), unit = "week")) %>%
  group_by(Week) %>%
  summarise(TotalArticles = n(), .groups = "drop")

all_weeks <- data.table(
  Week = seq(
    floor_date(as.Date("1950-01-02"), "week"),
    floor_date(as.Date("2025-12-31"), "week"),
    by = "week"
  )
)

weekly_total_articles <- all_weeks %>%
  left_join(weekly_total_articles, by = "Week") %>%
  mutate(TotalArticles = replace_na(TotalArticles, 0))

# Step 2 — create weekly budget dummy (= 1 in the week a budget falls in)
Budget_weekly_dummies <- all_weeks %>%
  left_join(
    budget_dates %>% mutate(Week = floor_date(as.Date(BudgetDate), unit = "week"),
                            weekly_dummy = 1) %>%
      select(Week, weekly_dummy),
    by = "Week") %>%
  replace_na(list(weekly_dummy = 0))

# Step 3 — add lag/lead dummies (±8 weeks)
for (i in 1:8) {
  Budget_weekly_dummies <- Budget_weekly_dummies %>%
    mutate(
      !!paste0("lag", i)  := as.integer(lag(weekly_dummy,  i, default = 0)),
      !!paste0("lead", i) := as.integer(lead(weekly_dummy, i, default = 0))
    )
}

# Step 4 — merge in mention counts and run regression
Budget_weekly_dummies <- Budget_weekly_dummies %>%
  left_join(weekly_budget_mentions, by = "Week") %>%
  mutate(N_mentions = replace_na(N_mentions, 0))

Budget_weekly_dummies <- Budget_weekly_dummies %>%
  left_join(weekly_total_articles, by = "Week") %>%
  mutate(
    TotalArticles = replace_na(TotalArticles, 0),
    log_mentions = log(N_mentions + 1),
    dlog_mentions = log_mentions - lag(log_mentions),
    mention_share = if_else(TotalArticles > 0, N_mentions / TotalArticles, NA_real_)
  )

# Totals
reg_weekly <- lm(N_mentions ~ weekly_dummy +
                   lag1 + lag2 + lag3 + lag4 + lag5 + lag6 + lag7 + lag8 +
                   lead1 + lead2 + lead3 + lead4 + lead5 + lead6 + lead7 + lead8,
                 data = Budget_weekly_dummies)
summary(reg_weekly)

# Growth
reg_weekly_dlog <- lm(
  dlog_mentions ~ weekly_dummy +
    lag1 + lag2 + lag3 + lag4 + lag5 + lag6 + lag7 + lag8 +
    lead1 + lead2 + lead3 + lead4 + lead5 + lead6 + lead7 + lead8,
  data = Budget_weekly_dummies
)
summary(reg_weekly_dlog)

# Share of total
reg_weekly_share <- lm(
  mention_share ~ weekly_dummy +
    lag1 + lag2 + lag3 + lag4 + lag5 + lag6 + lag7 + lag8 +
    lead1 + lead2 + lead3 + lead4 + lead5 + lead6 + lead7 + lead8,
  data = Budget_weekly_dummies
)

summary(reg_weekly_share)

# ── MONTHLY ───────────────────────────────────────────────────────────────────
monthly_total_articles <- articles %>%
  mutate(Month = floor_date(as.Date(Date), unit = "month")) %>%
  group_by(Month) %>%
  summarise(TotalArticles = n(), .groups = "drop")

all_months <- data.table(
  Month = seq(
    floor_date(as.Date("1950-01-02"), "month"),
    floor_date(as.Date("2025-12-31"), "month"),
    by = "month"
  )
)

monthly_total_articles <- all_months %>%
  left_join(monthly_total_articles, by = "Month") %>%
  mutate(TotalArticles = replace_na(TotalArticles, 0))

# Step 1 — aggregate mentions to monthly
monthly_budget_mentions <- daily_budget_mentions %>%
  mutate(Month = floor_date(as.Date(Date), unit = "month")) %>%
  group_by(Month) %>%
  summarise(N_mentions = sum(N_mentions, na.rm = TRUE), .groups = "drop")

# Step 2 — full monthly spine
all_months <- data.table(Month = seq(floor_date(as.Date("1950-01-02"), "month"),
                                     floor_date(as.Date("2025-12-31"), "month"),
                                     by = "month"))

# Step 3 — create monthly budget dummy (= 1 in the month a budget falls in)
Budget_monthly_dummies <- all_months %>%
  left_join(
    budget_dates %>% mutate(Month = floor_date(as.Date(BudgetDate), unit = "month"),
                            monthly_dummy = 1) %>%
      select(Month, monthly_dummy),
    by = "Month") %>%
  replace_na(list(monthly_dummy = 0))

# Step 4 — add lag/lead dummies (±6 months)
for (i in 1:6) {
  Budget_monthly_dummies <- Budget_monthly_dummies %>%
    mutate(
      !!paste0("lag", i)  := as.integer(lag(monthly_dummy,  i, default = 0)),
      !!paste0("lead", i) := as.integer(lead(monthly_dummy, i, default = 0))
    )
}

# Step 5 — merge in mention counts and run regression
Budget_monthly_dummies <- Budget_monthly_dummies %>%
  left_join(monthly_budget_mentions, by = "Month") %>%
  mutate(N_mentions = replace_na(N_mentions, 0))

Budget_monthly_dummies <- Budget_monthly_dummies %>%
  left_join(monthly_total_articles, by = "Month") %>%
  mutate(
    TotalArticles = replace_na(TotalArticles, 0),
    log_mentions = log(N_mentions + 1),
    dlog_mentions = log_mentions - lag(log_mentions),
    mention_share = if_else(TotalArticles > 0, N_mentions / TotalArticles, NA_real_)
  )

# Totals
reg_monthly <- lm(N_mentions ~ monthly_dummy +
                    lag1 + lag2 + lag3 + lag4 + lag5 + lag6 +
                    lead1 + lead2 + lead3 + lead4 + lead5 + lead6,
                  data = Budget_monthly_dummies)
summary(reg_monthly)

# Growth
reg_monthly_dlog <- lm(
  dlog_mentions ~ monthly_dummy +
    lag1 + lag2 + lag3 + lag4 + lag5 + lag6 +
    lead1 + lead2 + lead3 + lead4 + lead5 + lead6,
  data = Budget_monthly_dummies
)

summary(reg_monthly_dlog)

# Share
reg_monthly_share <- lm(
  mention_share ~ monthly_dummy +
    lag1 + lag2 + lag3 + lag4 + lag5 + lag6 +
    lead1 + lead2 + lead3 + lead4 + lead5 + lead6,
  data = Budget_monthly_dummies
)

summary(reg_monthly_share)

# Save the results

coef_map <- c(
  "daily_dummy"   = "Budget day",
  "weekly_dummy"  = "Budget week",
  "monthly_dummy" = "Budget month",
  
  "lag1"="Lag 1","lag2"="Lag 2","lag3"="Lag 3","lag4"="Lag 4",
  "lag5"="Lag 5","lag6"="Lag 6","lag7"="Lag 7","lag8"="Lag 8",
  "lag9"="Lag 9","lag10"="Lag 10","lag11"="Lag 11","lag12"="Lag 12",
  "lag13"="Lag 13","lag14"="Lag 14","lag15"="Lag 15","lag16"="Lag 16",
  "lag17"="Lag 17","lag18"="Lag 18","lag19"="Lag 19","lag20"="Lag 20",
  
  "lead1"="Lead 1","lead2"="Lead 2","lead3"="Lead 3","lead4"="Lead 4",
  "lead5"="Lead 5","lead6"="Lead 6","lead7"="Lead 7","lead8"="Lead 8",
  "lead9"="Lead 9","lead10"="Lead 10","lead11"="Lead 11","lead12"="Lead 12",
  "lead13"="Lead 13","lead14"="Lead 14","lead15"="Lead 15","lead16"="Lead 16",
  "lead17"="Lead 17","lead18"="Lead 18","lead19"="Lead 19","lead20"="Lead 20"
)

# -----------------------------------------
# DAILY TABLE
# -----------------------------------------

models_daily <- list(
  "Total Mentions" = reg_daily,
  "Growth Rate"    = reg_daily_dlog,
  "Mention Share"  = reg_daily_share
)

modelsummary(
  models_daily,
  output = "latex",
  coef_map = coef_map,
  stars = TRUE,
  statistic = "({std.error})",
  gof_omit = "IC|Log|Adj|RMSE|AIC|BIC",
  title = "Daily Budget Mention Regressions"
)

# -----------------------------------------
# WEEKLY TABLE
# -----------------------------------------

models_weekly <- list(
  "Total Mentions" = reg_weekly,
  "Growth Rate"    = reg_weekly_dlog,
  "Mention Share"  = reg_weekly_share
)

modelsummary(
  models_weekly,
  output = "latex",
  coef_map = coef_map,
  stars = TRUE,
  statistic = "({std.error})",
  gof_omit = "IC|Log|Adj|RMSE|AIC|BIC",
  title = "Weekly Budget Mention Regressions"
)

# -----------------------------------------
# MONTHLY TABLE
# -----------------------------------------

models_monthly <- list(
  "Total Mentions" = reg_monthly,
  "Growth Rate"    = reg_monthly_dlog,
  "Mention Share"  = reg_monthly_share
)

modelsummary(
  models_monthly,
  output = "latex",
  coef_map = coef_map,
  stars = TRUE,
  statistic = "({std.error})",
  gof_omit = "IC|Log|Adj|RMSE|AIC|BIC",
  title = "Monthly Budget Mention Regressions"
)

###################### Some summary statistics

summary_daily <- Budget_daily_dummies %>%
  summarise(
    Mean = mean(N_mentions, na.rm=TRUE),
    Median = median(N_mentions, na.rm=TRUE),
    SD = sd(N_mentions, na.rm=TRUE),
    Min = min(N_mentions, na.rm=TRUE),
    P95 = quantile(N_mentions,.95,na.rm=TRUE),
    Max = max(N_mentions, na.rm=TRUE),
    N=n()
  )

summary_weekly <- Budget_weekly_dummies %>%
  summarise(
    Mean = mean(N_mentions, na.rm=TRUE),
    Median = median(N_mentions, na.rm=TRUE),
    SD = sd(N_mentions, na.rm=TRUE),
    Min = min(N_mentions, na.rm=TRUE),
    P95 = quantile(N_mentions,.95,na.rm=TRUE),
    Max = max(N_mentions, na.rm=TRUE),
    N=n()
  )

summary_monthly <- Budget_monthly_dummies %>%
  summarise(
    Mean = mean(N_mentions, na.rm=TRUE),
    Median = median(N_mentions, na.rm=TRUE),
    SD = sd(N_mentions, na.rm=TRUE),
    Min = min(N_mentions, na.rm=TRUE),
    P95 = quantile(N_mentions,.95,na.rm=TRUE),
    Max = max(N_mentions, na.rm=TRUE),
    N=n()
  )

bind_rows(
  Daily=summary_daily,
  Weekly=summary_weekly,
  Monthly=summary_monthly,
  .id="Frequency"
)




############################# Regressions including the tax changes 
tax_events <- budgeteffects %>%
  mutate(
    BudgetDate = as.IDate(BudgetDate),
    TaxChange = Effect,
    AbsTaxChange = abs(TaxChange),
    TaxIncrease = if_else(TaxChange > 0, TaxChange, 0),
    TaxCut = if_else(TaxChange < 0, abs(TaxChange), 0)
  ) %>%
  group_by(BudgetDate) %>%
  summarise(
    TaxChange = sum(TaxChange, na.rm = TRUE),
    AbsTaxChange = sum(AbsTaxChange, na.rm = TRUE),
    TaxIncrease = sum(TaxIncrease, na.rm = TRUE),
    TaxCut = sum(TaxCut, na.rm = TRUE),
    .groups = "drop"
  )


Budget_daily_tax <- all_dates %>%
  mutate(Date = as.IDate(Date)) %>%
  left_join(
    tax_events %>%
      mutate(
        daily_dummy = 1
      ),
    by = c("Date" = "BudgetDate")
  ) %>%
  mutate(
    daily_dummy = replace_na(daily_dummy, 0),
    TaxChange = replace_na(TaxChange, 0),
    AbsTaxChange = replace_na(AbsTaxChange, 0),
    TaxIncrease = replace_na(TaxIncrease, 0),
    TaxCut = replace_na(TaxCut, 0)
  )

# Create lead/lag dummies and corresponding tax-change interaction variables
for (i in 1:20) {
  Budget_daily_tax <- Budget_daily_tax %>%
    mutate(
      !!paste0("lag", i) := as.integer(lag(daily_dummy, i, default = 0)),
      !!paste0("lead", i) := as.integer(lead(daily_dummy, i, default = 0)),
      
      !!paste0("TaxChange_lag", i) := lag(TaxChange, i, default = 0),
      !!paste0("TaxChange_lead", i) := lead(TaxChange, i, default = 0),
      
      !!paste0("AbsTaxChange_lag", i) := lag(AbsTaxChange, i, default = 0),
      !!paste0("AbsTaxChange_lead", i) := lead(AbsTaxChange, i, default = 0)
    )
}

Budget_daily_tax <- Budget_daily_tax %>%
  left_join(as.data.frame(daily_budget_mentions), by = "Date") %>%
  left_join(as.data.frame(daily_total_articles), by = "Date") %>%
  mutate(
    N_mentions = replace_na(N_mentions, 0),
    TotalArticles = replace_na(TotalArticles, 0),
    log_mentions = log(N_mentions + 1),
    dlog_mentions = log_mentions - lag(log_mentions),
    mention_share = if_else(TotalArticles > 0, N_mentions / TotalArticles, NA_real_),
    Year = year(Date)
  )

daily_abs_terms <- c(
  "AbsTaxChange",
  paste0("AbsTaxChange_lag", 1:20),
  paste0("AbsTaxChange_lead", 1:20)
)

reg_daily_log <- lm(as.formula(paste("log_mentions ~", paste(daily_abs_terms, collapse = " + "))), data = Budget_daily_tax)
summary(reg_daily_abs)

reg_daily_total <- lm(as.formula(paste("N_mentions ~", paste(daily_abs_terms, collapse = " + "))), data = Budget_daily_tax)
summary(reg_daily_total)

reg_daily_growthrate <- lm(as.formula(paste("dlog_mentions ~", paste(daily_abs_terms, collapse = " + "))), data = Budget_daily_tax)
summary(reg_daily_growthrate)

reg_daily_share <- lm(as.formula(paste("mention_share ~", paste(daily_abs_terms, collapse = " + "))), data = Budget_daily_tax)
summary(reg_daily_share)




#################### Weekly
weekly_tax_events <- tax_events %>%
  mutate(Week = floor_date(BudgetDate, unit = "week")) %>%
  group_by(Week) %>%
  summarise(
    TaxChange = sum(TaxChange, na.rm = TRUE),
    AbsTaxChange = sum(AbsTaxChange, na.rm = TRUE),
    TaxIncrease = sum(TaxIncrease, na.rm = TRUE),
    TaxCut = sum(TaxCut, na.rm = TRUE),
    weekly_dummy = 1,
    .groups = "drop"
  )

Budget_weekly_tax <- all_weeks %>%
  mutate(Week = as.Date(Week)) %>%
  left_join(weekly_tax_events, by = "Week") %>%
  mutate(
    weekly_dummy = replace_na(weekly_dummy, 0),
    TaxChange = replace_na(TaxChange, 0),
    AbsTaxChange = replace_na(AbsTaxChange, 0),
    TaxIncrease = replace_na(TaxIncrease, 0),
    TaxCut = replace_na(TaxCut, 0)
  )

for (i in 1:8) {
  Budget_weekly_tax <- Budget_weekly_tax %>%
    mutate(
      !!paste0("TaxChange_lag", i) := lag(TaxChange, i, default = 0),
      !!paste0("TaxChange_lead", i) := lead(TaxChange, i, default = 0),
      !!paste0("AbsTaxChange_lag", i) := lag(AbsTaxChange, i, default = 0),
      !!paste0("AbsTaxChange_lead", i) := lead(AbsTaxChange, i, default = 0),
      !!paste0("TaxIncrease_lag", i) := lag(TaxIncrease, i, default = 0),
      !!paste0("TaxIncrease_lead", i) := lead(TaxIncrease, i, default = 0),
      !!paste0("TaxCut_lag", i) := lag(TaxCut, i, default = 0),
      !!paste0("TaxCut_lead", i) := lead(TaxCut, i, default = 0)
    )
}

Budget_weekly_tax <- Budget_weekly_tax %>%
  left_join(weekly_budget_mentions, by = "Week") %>%
  left_join(weekly_total_articles, by = "Week") %>%
  mutate(
    N_mentions = replace_na(N_mentions, 0),
    TotalArticles = replace_na(TotalArticles, 0),
    log_mentions = log(N_mentions + 1),
    dlog_mentions = log_mentions - lag(log_mentions),
    mention_share = if_else(TotalArticles > 0, N_mentions / TotalArticles, NA_real_)
    )

weekly_abs_terms <- c(
  "AbsTaxChange",
  paste0("AbsTaxChange_lag", 1:8),
  paste0("AbsTaxChange_lead", 1:8)
)


reg_weekly_log <- lm(as.formula(paste("log_mentions ~", paste(weekly_abs_terms, collapse = " + "))), data = Budget_weekly_tax)
summary(reg_weekly_log)

reg_weekly_total <- lm(as.formula(paste("N_mentions ~", paste(weekly_abs_terms, collapse = " + "))), data = Budget_weekly_tax)
summary(reg_weekly_total)

reg_weekly_growthrate <- lm(as.formula(paste("dlog_mentions ~", paste(weekly_abs_terms, collapse = " + "))), data = Budget_weekly_tax)
summary(reg_weekly_growthrate)

reg_weekly_share <- lm(as.formula(paste("mention_share ~", paste(weekly_abs_terms, collapse = " + "))), data = Budget_weekly_tax)
summary(reg_weekly_share)





# Monthly
monthly_tax_events <- tax_events %>%
  mutate(Month = floor_date(BudgetDate, unit = "month")) %>%
  group_by(Month) %>%
  summarise(
    TaxChange = sum(TaxChange, na.rm = TRUE),
    AbsTaxChange = sum(AbsTaxChange, na.rm = TRUE),
    TaxIncrease = sum(TaxIncrease, na.rm = TRUE),
    TaxCut = sum(TaxCut, na.rm = TRUE),
    monthly_dummy = 1,
    .groups = "drop"
  )

Budget_monthly_tax <- all_months %>%
  mutate(Month = as.Date(Month)) %>%
  left_join(monthly_tax_events, by = "Month") %>%
  mutate(
    monthly_dummy = replace_na(monthly_dummy, 0),
    TaxChange = replace_na(TaxChange, 0),
    AbsTaxChange = replace_na(AbsTaxChange, 0),
    TaxIncrease = replace_na(TaxIncrease, 0),
    TaxCut = replace_na(TaxCut, 0)
  )

for (i in 1:6) {
  Budget_monthly_tax <- Budget_monthly_tax %>%
    mutate(
      !!paste0("TaxChange_lag", i) := lag(TaxChange, i, default = 0),
      !!paste0("TaxChange_lead", i) := lead(TaxChange, i, default = 0),
      !!paste0("AbsTaxChange_lag", i) := lag(AbsTaxChange, i, default = 0),
      !!paste0("AbsTaxChange_lead", i) := lead(AbsTaxChange, i, default = 0),
      !!paste0("TaxIncrease_lag", i) := lag(TaxIncrease, i, default = 0),
      !!paste0("TaxIncrease_lead", i) := lead(TaxIncrease, i, default = 0),
      !!paste0("TaxCut_lag", i) := lag(TaxCut, i, default = 0),
      !!paste0("TaxCut_lead", i) := lead(TaxCut, i, default = 0)
    )
}

Budget_monthly_tax <- Budget_monthly_tax %>%
  left_join(monthly_budget_mentions, by = "Month") %>%
  left_join(monthly_total_articles, by = "Month") %>%
  mutate(
    N_mentions = replace_na(N_mentions, 0),
    TotalArticles = replace_na(TotalArticles, 0),
    log_mentions = log(N_mentions + 1),
    dlog_mentions = log_mentions - lag(log_mentions),
    mention_share = if_else(TotalArticles > 0, N_mentions / TotalArticles, NA_real_),
    MonthFE = factor(month(Month))
  )

monthly_tax_terms <- c(
  "TaxChange",
  paste0("TaxChange_lag", 1:6),
  paste0("TaxChange_lead", 1:6)
)

reg_monthly_log <- lm(as.formula(paste("log_mentions ~", paste(monthly_tax_terms, collapse = " + "))), data = Budget_monthly_tax)
summary(reg_monthly_log)

reg_monthly_total <- lm(as.formula(paste("N_mentions ~", paste(monthly_tax_terms, collapse = " + "))), data = Budget_monthly_tax)
summary(reg_monthly_total)

reg_monthly_growthrate <- lm(as.formula(paste("dlog_mentions ~", paste(monthly_tax_terms, collapse = " + "))), data = Budget_monthly_tax)
summary(reg_monthly_growthrate)

reg_monthly_share <- lm(as.formula(paste("mention_share ~", paste(monthly_tax_terms, collapse = " + "))), data = Budget_monthly_tax)
summary(reg_monthly_share)

coef_map_tax <- c(
  "AbsTaxChange" = "Absolute Tax Change"
)

# Add lag labels
for(i in 1:20){
  coef_map_tax[paste0("AbsTaxChange_lag", i)] <- paste("Lag", i)
}

# Add lead labels
for(i in 1:20){
  coef_map_tax[paste0("AbsTaxChange_lead", i)] <- paste("Lead", i)
}

coef_map_tax2 <- c(
  "TaxChange" = "Tax Change"
)

# Add lag labels
for(i in 1:20){
  coef_map_tax2[paste0("TaxChange_lag", i)] <- paste("Lag", i)
}

# Add lead labels
for(i in 1:20){
  coef_map_tax2[paste0("TaxChange_lead", i)] <- paste("Lead", i)
}

# -----------------------------------------
# DAILY TABLE
# -----------------------------------------

models_daily <- list(
  "Total Mentions" = reg_daily_total,
  "Log of Mentions" = reg_daily_log,
  "Growth Rate"    = reg_daily_growthrate,
  "Mention Share"  = reg_daily_share
)

modelsummary(
  models_daily,
  output = "latex",
  stars = TRUE,
  coef_map= coef_map_tax,
  statistic = "({std.error})",
  gof_omit = "IC|Log|Adj|RMSE|AIC|BIC",
  title = "Daily Budget Mention Regressions"
)

# -----------------------------------------
# WEEKLY TABLE
# -----------------------------------------

models_weekly <- list(
  "Total Mentions" = reg_weekly_total,
  "Log of Mentions" = reg_weekly_log,
  "Growth Rate"    = reg_weekly_growthrate,
  "Mention Share"  = reg_weekly_share
  )

modelsummary(
  models_weekly,
  output = "latex",
  coef_map = coef_map_tax,
  stars = TRUE,
  statistic = "({std.error})",
  gof_omit = "IC|Log|Adj|RMSE|AIC|BIC",
  title = "Weekly Budget Mention Regressions"
)

# -----------------------------------------
# MONTHLY TABLE
# -----------------------------------------

models_monthly <- list(
  "Total Mentions" = reg_monthly_total,
  "Log of Mentions" = reg_monthly_log,
  "Growth Rate"    = reg_monthly_growthrate,
  "Mention Share"  = reg_monthly_share
)

modelsummary(
  models_monthly,
  output = "latex",
  coef_map = coef_map_tax2,
  stars = TRUE,
  statistic = "({std.error})",
  gof_omit = "IC|Log|Adj|RMSE|AIC|BIC",
  title = "Monthly Budget Mention Regressions"
)








library(ggplot2)



# Prepare tax effects
BudgetEffects_plot <- budgeteffects %>%
  transmute(
    Date = as.Date(BudgetDate),
    TaxEffect = abs(Effect)
  )

# Prepare mentions
Mentions_plot <- daily_budget_mentions %>%
  transmute(
    Date = as.Date(Date),
    Mentions = N_mentions
  )

# Merge
PlotData <- full_join(BudgetEffects_plot, Mentions_plot, by = "Date") %>%
  arrange(Date)

# Replace missing values with 0
PlotData <- PlotData %>%
  mutate(
    TaxEffect = replace_na(TaxEffect, 0),
    Mentions = replace_na(Mentions, 0)
  )

# Standardize
PlotData <- PlotData %>%
  mutate(
    TaxEffect_z = as.numeric(scale(TaxEffect)),
    Mentions_z  = as.numeric(scale(Mentions))
  )

# Long format
PlotData_long <- PlotData %>%
  select(Date, TaxEffect_z, Mentions_z) %>%
  pivot_longer(
    cols = -Date,
    names_to = "Series",
    values_to = "Value"
  )

# Plot
ggplot(PlotData_long,
       aes(x = Date, y = Value, color = Series)) +
  geom_line(linewidth = 0.8) +
  labs(
    title = "Standardized Tax Effects and Budget Mentions",
    x = NULL,
    y = "Standardized Value (z-score)",
    color = NULL
  ) +
  theme_minimal(base_size = 13)
