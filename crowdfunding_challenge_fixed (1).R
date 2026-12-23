# =====================================================================
# The Crowdfunding Challenge in R
# What can the language of a pitch tell us about its chances of
# reaching its funding goal?
#
# Guest lecture by Dr. Madeleine Meurer
# Rotterdam School of Management, Erasmus University
#
# Data: 400 Kickstarter hardware campaigns (200 reached their funding
# goal, 200 fell short), drawn at random from 1,005 hardware campaigns
# whose story (the "Story" section of the project page) runs to at
# least 100 words. Launched 2009 to 2017.
# =====================================================================


# Storyline: one question, your prediction, then the five steps of
# computational text analysis (each time: the idea, then the same step in R).
#   Part 1 (45 min): your story and prediction; steps 1 to 3, text becomes numbers
#   15 minute break
#   Part 2 (45 min): step 4 analyse, step 5 validate; revise your story

# ---------------------------------------------------------------------
# 0. SET UP
# ---------------------------------------------------------------------
# Run once if needed:
# install.packages(c("dplyr", "ggplot2", "stringr", "readr", "tidytext"))
#
# Optional live sentiment setup (run in a fresh R session before class):
# install.packages("text")
# text::textrpp_install()
# text::textrpp_initialize()
# reticulate::py_config()
# reticulate::py_module_available("torch")        # should return TRUE
# reticulate::py_module_available("transformers") # should return TRUE
# In each fresh session, initialize the configured environment before running
# this script with live_sentiment = TRUE. The first run downloads the model.

live_sentiment <- FALSE

library(dplyr)
library(ggplot2)
library(stringr)
library(readr)
library(tidytext)

# ---------------------------------------------------------------------
# YOUR TURN: CHOOSE A STORY AND MAKE A PREDICTION
# ---------------------------------------------------------------------
# A campaign story of 100 to 300 words: a real Kickstarter story you would
# back, or one for a product idea of your own. At the end of the session it
# is compared with successful hardware campaigns.
my_story <- "Here in my garage, I’ve got a Lamborghini, seven bookshelves, and one folding chair. The Lamborghini gets your attention. The books are where I got the ideas for this course. The folding chair is where I sat when I realized how much it would cost to film 67 lessons. I’m Tai Lopez. I built The 67 Steps for people who want to start a business or make a change but keep getting stuck on what to do first. Each lesson takes one idea from a book or a mentor and gives you something to try that week. In the first lesson, you’ll talk to three potential customers about your idea. Your mom can be one of them if she’s willing to tell you what she’d actually pay. I'm raising $10,000 to film the lessons, edit them, and make a workbook. Pledge $10 and I’ll send you the first five lessons. Pledge $49 and you’ll get all 67 and the workbook. Pledge $99 and you can join a live session where I’ll give feedback on your business idea. You can give me feedback on mine for free. I assume several of you are already typing. Back the campaign and help me make The 67 Steps. Step 68 is figuring out how to get the Lamborghini out of the garage now that the bookshelves are in."

# Write down what you expect. Successful stories are ...
#   ... shorter / longer / no different?
#   ... more positive / less positive / no different?
#   ... address backers ("you") more / less / no differently?


# ---------------------------------------------------------------------
# STEP 1 OF 5: DEFINE AND COLLECT
# Constructs: length, sentiment, direct address
# Data: 400 Kickstarter hardware stories, loaded straight from the web
# ---------------------------------------------------------------------
data_url <- paste0("https://drive.google.com/uc?export=download",
                   "&id=1c_GLGSIwDYtkI_yELSFgiaOGppdkSNFi")
stories  <- read_csv(data_url) %>%
  mutate(success = as.integer(state == "successful"))

glimpse(stories)
table(stories$state)

# Read the opening of one story from each group before you measure anything
stories %>% filter(state == "successful") %>% slice(1) %>% pull(story) %>% str_sub(1, 600)
stories %>% filter(state == "failed")     %>% slice(1) %>% pull(story) %>% str_sub(1, 600)


# ---------------------------------------------------------------------
# STEP 2 OF 5: PREPROCESS
# Count words; split each story into sentences and keep the first ten
# ---------------------------------------------------------------------

# Length: number of words in the whole story
stories <- stories %>%
  mutate(words = str_count(story, "\\S+"))

# Sentences: the opening (first 10 sentences) of each story, which is what
# a backer reads first and keeps the model run short
opening_sentences <- function(df, max_sentences = 10) {
  df %>%
    select(campaign_id, story) %>%
    unnest_tokens(sentence, story, token = "sentences", to_lower = FALSE) %>%
    mutate(n_words = str_count(sentence, "\\S+")) %>%
    filter(n_words >= 3) %>%
    group_by(campaign_id) %>%
    slice_head(n = max_sentences) %>%
    ungroup() %>%
    mutate(sentence = word(sentence, 1, pmin(n_words, 200)))
}

sentences <- opening_sentences(stories)
nrow(sentences)   # about 3,900


# ---------------------------------------------------------------------
# STEP 3 OF 5: OPERATIONALISE
# Bottom up: a language model scores sentiment
# Top down: count "you" words
# ---------------------------------------------------------------------

# Sentiment with a transformer language model: DistilBERT (Sanh et al.,
# 2019) fine tuned on the Stanford Sentiment Treebank. It reads each
# sentence in context and returns the probability that it is positive.
model_name <- "distilbert-base-uncased-finetuned-sst-2-english"

classify_sentences <- function(sentences) {
  pred <- text::textClassify(model_info = model_name,
                             texts = sentences$sentence,
                             model_type = "fine-tuned")
  sentences %>%
    mutate(label      = toupper(pred[[1]]),
           score      = pred[[2]],
           p_positive = if_else(label == "POSITIVE", score, 1 - score))
}

# Start with the sentiment scores supplied for the 400 campaigns.
# Live mode tries three examples before scoring the corpus.
stories <- stories %>% mutate(sentiment = nlp_sentiment)
scored_sentences <- NULL

if (live_sentiment) {
  scored_sentences <- tryCatch({
    examples <- tibble(sentence = c(
      "A good board game for families.",
      "Not a good board game for families.",
      "Never charge your bike light again."))
    print(classify_sentences(examples))
    classify_sentences(sentences)
  }, error = function(err) {
    message("Live sentiment unavailable. Using the supplied campaign scores. ",
            conditionMessage(err))
    NULL
  })
}

if (!is.null(scored_sentences)) {
  stories <- stories %>%
    select(-sentiment) %>%
    left_join(scored_sentences %>%
                group_by(campaign_id) %>%
                summarise(sentiment = mean(p_positive)),
              by = "campaign_id")
}

# Direct address: second person words per 100 words
# ("you" also catches you're, you'll, you've and you'd)
you_words <- "\\b(you|your|yours|yourself|yourselves)\\b"

stories <- stories %>%
  mutate(
    you_count = str_count(str_to_lower(story), you_words),
    you_rate  = 100 * you_count / words
  )

# Text has become numbers: does every story have three of them?
summary(stories %>% select(words, sentiment, you_rate))

# ---------------------------------------------------------------------
# 15 MINUTE BREAK
# ---------------------------------------------------------------------

# Quick look at high and low sentiment scores and direct address.
if (!is.null(scored_sentences)) {
  print(scored_sentences %>% slice_max(p_positive, n = 5, with_ties = FALSE) %>%
          select(p_positive, sentence))
  print(scored_sentences %>% slice_min(p_positive, n = 5, with_ties = FALSE) %>%
          select(p_positive, sentence))
} else {
  print(stories %>% arrange(desc(sentiment)) %>% select(sentiment, name) %>% head(5))
  print(stories %>% arrange(sentiment) %>% select(sentiment, name) %>% head(5))
}
stories %>% arrange(desc(you_rate)) %>% select(you_rate, name) %>% head(3)

# ---------------------------------------------------------------------
# STEP 4 OF 5: ANALYSE  (already have numeric indicators? start here)
# ---------------------------------------------------------------------
# Reminder: t.test() compares two means (Welch version, unequal variances
# allowed); wilcox.test() compares ranks and suits skewed variables such
# as story length; glm(..., family = binomial) is logistic regression,
# and exp(coef()) turns its coefficients into odds ratios.

# Descriptive statistics by outcome
stories %>%
  group_by(state) %>%
  summarise(
    n              = n(),
    median_words   = median(words),
    mean_sentiment = mean(sentiment),
    mean_you_rate  = mean(you_rate)
  )

# Visualise one measure at a time
ggplot(stories, aes(x = state, y = words, fill = state)) +
  geom_boxplot(show.legend = FALSE) +
  scale_y_log10() +
  labs(x = NULL, y = "Words in story (log scale)",
       title = "Story length by outcome") +
  theme_minimal()

ggplot(stories, aes(x = sentiment, fill = state)) +
  geom_density(alpha = 0.5) +
  labs(x = "Average probability that an opening sentence is positive",
       y = "Density", title = "Opening sentiment by outcome") +
  theme_minimal()

ggplot(stories, aes(x = you_rate, fill = state)) +
  geom_density(alpha = 0.5) +
  labs(x = "'You' words per 100 words", y = "Density",
       title = "Direct address by outcome") +
  theme_minimal()

# Are the differences statistically significant?
wilcox.test(words ~ state, data = stories)   # length is very skewed
t.test(sentiment ~ state, data = stories)
t.test(you_rate  ~ state, data = stories)

# All three measures together: logistic regression
model_text <- glm(success ~ log(words) + sentiment + you_rate,
                  data = stories, family = binomial)
summary(model_text)
exp(coef(model_text))   # odds ratios

# Does language still matter once we know the funding goal?
model_goal <- glm(success ~ log(words) + sentiment + you_rate + log(goal_usd),
                  data = stories, family = binomial)
summary(model_goal)
exp(coef(model_goal))

# How well do the models predict success?
accuracy <- function(m) mean((predict(m, type = "response") > 0.5) == stories$success)
accuracy(model_text)
accuracy(model_goal)
# benchmark: half of the campaigns succeeded, so guessing gets 50%

# Back to your prediction: did it hold up?


# ---------------------------------------------------------------------
# STEP 5 OF 5: VALIDATE
# ---------------------------------------------------------------------
# Construct validity: read the text and decide whether the scores make sense.
set.seed(5)
if (!is.null(scored_sentences)) {
  print(scored_sentences %>% slice_sample(n = 10) %>% select(p_positive, sentence))
} else {
  openings <- sentences %>%
    group_by(campaign_id) %>%
    summarise(opening = paste(sentence, collapse = " "))
  print(stories %>% slice_sample(n = 5) %>%
          inner_join(openings, by = "campaign_id") %>%
          select(sentiment, opening), width = Inf)
}

# Predictive validity: train on 300 campaigns, test on the 100 left out
set.seed(1)
train   <- sample(nrow(stories), 300)
m_train <- glm(success ~ log(words) + sentiment + you_rate + log(goal_usd),
               data = stories[train, ], family = binomial)
p_test  <- predict(m_train, newdata = stories[-train, ], type = "response")
mean((p_test > 0.5) == stories$success[-train])   # accuracy on unseen campaigns


# ---------------------------------------------------------------------
# BONUS. WHO IS SPEAKING? "I" VERSUS "WE"
# ---------------------------------------------------------------------
i_words  <- "\\b(i|me|my|mine|myself)\\b"
we_words <- "\\b(we|us|our|ours|ourselves)\\b"

stories <- stories %>%
  mutate(
    i_rate  = 100 * str_count(str_to_lower(story), i_words)  / words,
    we_rate = 100 * str_count(str_to_lower(story), we_words) / words
  )

stories %>%
  group_by(state) %>%
  summarise(mean_i_rate = mean(i_rate), mean_we_rate = mean(we_rate))

t.test(i_rate  ~ state, data = stories)
t.test(we_rate ~ state, data = stories)


# ---------------------------------------------------------------------
# YOUR TURN: SCORE AND REVISE YOUR STORY
# ---------------------------------------------------------------------

# When live scoring is unavailable, compare draft length and direct address.
# Fit the draft feedback model using the same two measures.
draft_model <- glm(success ~ log(words) + you_rate,
                   data = stories, family = binomial)

score_story <- function(text) {
  w <- str_count(text, "\\S+")
  if (length(w) != 1L || is.na(w) || w == 0L) {
    stop("Enter one nonempty campaign story.")
  }
  yc <- str_count(str_to_lower(text), you_words)
  new <- data.frame(words = w, you_rate = 100 * yc / w)
  winners <- stories %>% filter(success == 1)
  result <- data.frame(
    words = w,
    you_rate = round(new$you_rate, 1),
    i_rate = round(100 * str_count(str_to_lower(text), i_words) / w, 1),
    we_rate = round(100 * str_count(str_to_lower(text), we_words) / w, 1),
    pct_length_vs_winners = round(100 * mean(winners$words <= w)),
    pitch_score_length_and_address =
      round(predict(draft_model, newdata = new, type = "response"), 2)
  )

  if (!is.null(scored_sentences)) {
    opening <- opening_sentences(tibble(campaign_id = 1, story = text))
    s <- if (nrow(opening) > 0) mean(classify_sentences(opening)$p_positive) else NA_real_
    new$sentiment <- s
    result$sentiment <- round(s, 2)
    result$pct_sentiment_vs_winners <- round(100 * mean(winners$sentiment <= s))
    result$pitch_score_with_sentiment <-
      round(predict(model_text, newdata = new, type = "response"), 2)
  }
  result
}

# These scores describe how a draft compares with a balanced sample of
# historical hardware campaigns. Use them as prompts for revision.
score_story(my_story)

# See how the model read each sentence of your story, if live scoring works.
if (!is.null(scored_sentences)) {
  opening <- opening_sentences(tibble(campaign_id = 1, story = my_story))
  if (nrow(opening) > 0) {
    print(classify_sentences(opening) %>% select(p_positive, sentence))
  }
}

# Revise the wording, then compare the versions side by side.
version_1 <- my_story
version_2 <- ""
if (nzchar(trimws(version_2))) {
  print(bind_rows(score_story(version_1), score_story(version_2)))
}

# Demo from the slides (an invented solar bike light, two versions)
demo_1 <- "I have been working on this project for almost two years and I am very excited to finally share it. I am an engineer and I love cycling, but I was always annoyed that my bike lights ran out of battery. So I decided to build my own solar bike light. I made several prototypes in my garage and I think the current version works well. Now I need money to pay for the moulds and the first production run. I have talked to a factory and I know what it will cost. If I reach my goal, I will be able to start production in spring. Any support would mean a lot to me, and I promise to keep my backers updated. Thank you for reading and for helping me make this happen."
demo_2 <- "Never charge your bike light again. Our solar light recharges while you ride and keeps shining for twelve hours after a single sunny afternoon. We are two engineers from Rotterdam who tested more than thirty prototypes on rainy Dutch roads, so you can count on it in any weather. The light clicks onto any handlebar in seconds, and its aluminium case survives drops, rain and frost. Your pledge pays for the moulds and our first production run with a certified factory that we have already visited. As a backer, you get the light at almost half the future retail price, and you choose the colour first. Join us, back the project today, and ride safely through every dark winter evening."
bind_rows(score_story(demo_1), score_story(demo_2))

# Which version makes a more persuasive case to backers?
# And what do these three numbers NOT capture?
