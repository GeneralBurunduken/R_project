################################################################################
#                                                                              #
#   R PROJECT 2026 - GTA VI IN THE BALTICS                                     #
#   Economic Statistics, SSE Riga                                              #
#                                                                              #
#   Save this script in the same folder as the four Excel files, then:         #
#   Session -> Set Working Directory -> To Source File Location                #
#                                                                              #
################################################################################

rm(list = ls())

library(readxl)
library(tidyverse)

# Import the four files
survey <- read_excel("gta6_survey_data.xlsx")
wiki   <- read_excel("wikipedia_views_data.xlsx")
stock  <- read_excel("stock_data.xlsx")
events <- read_excel("events_data.xlsx")

# First look at the data
str(survey)
summary(survey)
head(wiki)
head(stock)
events


# ==============================================================================
# Q1 - Can we trust our survey data?
# ==============================================================================

# --- Task 1.1 Missing and impossible values -----------------------------------

# (a) Number of respondents and missing values in each variable
nrow(survey)
colSums(is.na(survey))

# (b) How many respondents report more than 168 hours?
sum(survey$hours_week1 > 168, na.rm = TRUE)

survey %>%
  filter(hours_week1 > 168) %>%
  select(respondent_id, platform, hours_week1)

# Replace these values by missing values
survey <- survey %>%
  mutate(hours_week1 = ifelse(hours_week1 > 168, NA, hours_week1))

sum(is.na(survey$hours_week1))     # missing hours now: 14 + 3 = 17
mean(is.na(survey$hours_week1))    # share of respondents with missing hours

# (c) We do not delete these respondents: only their hours are wrong,
#     their other answers are still useful.


# --- Task 1.2 Who answered? ---------------------------------------------------

survey %>% count(country, platform)
survey %>% count(platform)

mean(survey$platform == "PS5")            # share on PS5
mean(survey$platform == "Xbox Series")    # share on Xbox


# ==============================================================================
# Q2 - Good value for 80 euros? Would customers recommend the game?
# ==============================================================================

# --- Task 2.1 Price per hour of play ------------------------------------------

# (a) New variable (missing if the hours are missing)
survey <- survey %>%
  mutate(price_per_hour = price_paid_eur / hours_week1)

# (b) Mean, median and histogram
sum(!is.na(survey$price_per_hour))     # number of customers with a price per hour
mean(survey$price_per_hour, na.rm = TRUE)
median(survey$price_per_hour, na.rm = TRUE)

survey %>%
  filter(!is.na(price_per_hour)) %>%
  ggplot(aes(x = price_per_hour)) +
  geom_histogram(binwidth = 2, fill = "steelblue") +
  labs(title = "Price per hour of play in the first week",
       x = "Euros per hour of play", y = "Number of customers") +
  theme_minimal()
ggsave("figure_1.png", width = 7, height = 3.2)

# (c) The few customers with a very high price hardly played
survey %>%
  filter(price_per_hour > 50) %>%
  summarise(n = n(), max_hours = max(hours_week1))


# --- Task 2.2 Would customers recommend the game? -----------------------------

# (a) Share who would recommend the game
n_answers <- sum(!is.na(survey$recommend))
n_answers
sum(survey$recommend, na.rm = TRUE)
p_hat <- mean(survey$recommend, na.rm = TRUE)
p_hat

# (b) 95% confidence interval
se <- sqrt(p_hat * (1 - p_hat) / n_answers)
p_hat - 1.96 * se
p_hat + 1.96 * se

# (c) Test H0: p = 0.80 against H1: p < 0.80
n_answers * 0.80 * (1 - 0.80)     # rule of thumb: should be above 9
z <- (p_hat - 0.80) / sqrt(0.80 * (1 - 0.80) / n_answers)
z
pnorm(z)                          # p-value


# ==============================================================================
# Q3 - Do PS5 and Xbox customers have the same experience?
# ==============================================================================

# --- Task 3.1 Hours played on PS5 and Xbox ------------------------------------

# (a) Number of respondents, mean and standard deviation
hours_table <- survey %>%
  filter(!is.na(hours_week1)) %>%
  group_by(platform) %>%
  summarise(n          = n(),
            mean_hours = mean(hours_week1),
            sd_hours   = sd(hours_week1))
hours_table
hours_table$sd_hours     # the same column with more decimals

survey %>%
  filter(!is.na(hours_week1)) %>%
  ggplot(aes(x = hours_week1)) +
  geom_histogram(binwidth = 2, fill = "steelblue") +
  facet_wrap(~ platform, ncol = 1) +      # one above the other
  labs(title = "Hours played in the first week",
       x = "Hours played", y = "Number of customers") +
  theme_minimal()
ggsave("figure_2.png", width = 7, height = 3.8)

# (b) F test: Xbox (row 2) has the bigger variance, so it goes on top
f <- hours_table$sd_hours[2]^2 / hours_table$sd_hours[1]^2
f     # bigger than 2.067 (compendium, Table 9b), so we reject H0

# (c) The variances are different, so we use the Welch test
t.test(hours_week1 ~ platform, data = survey, var.equal = FALSE)


# --- Task 3.2 Crashes ---------------------------------------------------------

# (a) Our own function: test of two Poisson rates, H1: rate 1 > rate 2
test_two_rates <- function(count1, count2, time1, time2) {
  rate1   <- count1 / time1
  rate2   <- count2 / time2
  z       <- (rate1 - rate2) / sqrt(rate1 / time1 + rate2 / time2)
  p_value <- 1 - pnorm(z)
  result  <- data.frame(rate1, rate2, z, p_value)
  return(result)
}

# Check with the lecture example (fire deaths): z = 2.80, p-value = 0.003
test_two_rates(419, 199, 5, 3)

# (b) Total crashes and total hours for each console
crashes <- survey %>%
  filter(!is.na(hours_week1), !is.na(crashes_week1)) %>%
  group_by(platform) %>%
  summarise(n             = n(),
            total_crashes = sum(crashes_week1),
            total_hours   = sum(hours_week1)) %>%
  mutate(crash_rate = total_crashes / total_hours)
crashes
crashes$total_hours     # the same column with more decimals

# (c) Does the game crash more often on Xbox (row 2) than on PS5 (row 1)?
test_two_rates(crashes$total_crashes[2], crashes$total_crashes[1],
               crashes$total_hours[2],   crashes$total_hours[1])
crashes$crash_rate[2] / crashes$crash_rate[1]     # how many times higher


# ==============================================================================
# Q4 - Is a survey of only 30 customers good enough?
# ==============================================================================

# --- Task 4.1 Surveys of 30 customers -----------------------------------------

# (a) We pretend that these 632 customers are all PixelPort buyers
buyers <- survey %>% filter(!is.na(recommend))
nrow(buyers)
p_true <- mean(buyers$recommend)
p_true

# (b) sample() draws one survey, replicate() repeats it 1,000 times
set.seed(2026)     # gives the same random draws every time
shares_30 <- replicate(1000, mean(sample(buyers$recommend, 30, replace = TRUE)))

# (c) Share and 95% confidence interval of each survey
surveys_30 <- data.frame(customers = 30, share = shares_30) %>%
  mutate(se         = sqrt(share * (1 - share) / 30),
         ci_low     = share - 1.96 * se,
         ci_high    = share + 1.96 * se,
         contains_p = ifelse(ci_low <= p_true & ci_high >= p_true, 1, 0))
head(surveys_30)

# (d) The histogram is drawn together with Task 4.2 below

# (e) Standard deviation of the shares and theoretical standard error
sd(surveys_30$share)
sqrt(p_true * (1 - p_true) / 30)
1.96 * sqrt(p_true * (1 - p_true) / 30)     # margin of error
min(surveys_30$share)
max(surveys_30$share)

# (f) Share of confidence intervals that contain the true p, rule of thumb
mean(surveys_30$contains_p)
30 * p_true * (1 - p_true)                  # should be above 9


# --- Task 4.2 Surveys of 200 customers ----------------------------------------

set.seed(2026)
shares_200 <- replicate(1000, mean(sample(buyers$recommend, 200, replace = TRUE)))

surveys_200 <- data.frame(customers = 200, share = shares_200) %>%
  mutate(se         = sqrt(share * (1 - share) / 200),
         ci_low     = share - 1.96 * se,
         ci_high    = share + 1.96 * se,
         contains_p = ifelse(ci_low <= p_true & ci_high >= p_true, 1, 0))

sd(surveys_200$share)
sqrt(p_true * (1 - p_true) / 200)
1.96 * sqrt(p_true * (1 - p_true) / 200)    # margin of error
min(surveys_200$share)
max(surveys_200$share)
mean(surveys_200$contains_p)
200 * p_true * (1 - p_true)                 # should be above 9
sqrt(200 / 30)                              # standard error: how many times smaller

# (d) Histograms of the shares for 30 and 200 customers, red line = true p
all_surveys <- data.frame(customers = c(surveys_30$customers, surveys_200$customers),
                          share     = c(surveys_30$share, surveys_200$share))

ggplot(all_surveys, aes(x = share)) +
  geom_histogram(binwidth = 1 / 30, fill = "steelblue") +
  geom_vline(xintercept = p_true, color = "red") +
  facet_wrap(~ customers, ncol = 1) +
  labs(title = "1,000 surveys of 30 customers and 1,000 surveys of 200 customers",
       x = "Share who would recommend the game", y = "Number of surveys") +
  theme_minimal()
ggsave("figure_3.png", width = 7, height = 3.8)


# ==============================================================================
# Q5 - How much attention does GTA VI get online?
# ==============================================================================

# --- Task 5.1 Attention over time ---------------------------------------------

# Short names of the five news days
events <- events %>%
  mutate(news = c("First delay", "Trailer 2", "Second delay", "Reviews", "Launch"))

# (a) English article on GTA VI: add up the daily views by week
english <- wiki %>%
  filter(language == "en", article == "GTA VI") %>%
  arrange(date)
n <- nrow(english)

# Day 1 is Wednesday 1 January 2025, so days 1-5 are week 0 and
# days 6-12 (Monday to Sunday) are week 1, days 13-19 are week 2, ...
weekly <- english %>%
  mutate(day  = 1:n,
         week = round((day - 2) / 7)) %>%
  group_by(week) %>%
  summarise(first_day    = min(date),
            days         = n(),
            weekly_views = sum(views))

head(weekly)
weekly %>% arrange(desc(weekly_views)) %>% head(4)     # busiest weeks
median(weekly$weekly_views)                            # a typical week

# (b) Weekly views on a logarithmic axis, red lines = the five news days
ggplot(weekly, aes(x = first_day, y = weekly_views)) +
  geom_line(color = "steelblue") +
  geom_vline(xintercept = events$date, color = "red", linetype = "dashed") +
  scale_y_log10(breaks = c(100000, 1000000),
                labels = c("100,000", "1,000,000")) +
  labs(title = "Weekly views of the English Wikipedia article on GTA VI",
       x = NULL, y = "Views per week (log scale)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
ggsave("figure_4.png", width = 7, height = 3.2)

# (c) Views on each news day and on the day before
#     (views[1:(n - 1)] is the column "views" moved one row down)
english <- english %>%
  mutate(day_before    = c(NA, views[1:(n - 1)]),
         times_as_many = views / day_before)

events %>%
  left_join(english, by = "date") %>%
  select(news, date, day_before, views, times_as_many)


# --- Task 5.2 Did the launch increase attention in Latvian? -------------------

# (a) The last 45 days in the file are the 28 days before the launch
#     and the 17 days from the launch
launch <- events$date[5]

latvian <- wiki %>%
  filter(language == "lv", article == "GTA VI") %>%
  arrange(desc(date)) %>%
  head(45) %>%
  mutate(period = ifelse(date < launch, "before", "after"))

latvian_table <- latvian %>%
  group_by(period) %>%
  summarise(first_day    = min(date),
            last_day     = max(date),
            total_views  = sum(views),
            days         = n(),
            mean_per_day = mean(views))
latvian_table

# (b) Is the daily rate higher after (row 1) than before (row 2) the launch?
test_two_rates(latvian_table$total_views[1], latvian_table$total_views[2],
               latvian_table$days[1],        latvian_table$days[2])
latvian_table$mean_per_day[1] / latvian_table$mean_per_day[2]

# Views on each day from the launch: how long did the interest last?
latvian %>%
  filter(period == "after") %>%
  arrange(date) %>%
  select(date, views)


# ==============================================================================
# Q6 - Does GTA VI news move the Take-Two stock?
# ==============================================================================

# --- Task 6.1 Daily returns ---------------------------------------------------

# "before" = closing price of the previous trading day (one row higher)
stock <- stock %>% arrange(date)
n <- nrow(stock)

stock <- stock %>%
  mutate(ttwo_before  = c(NA, ttwo_close[1:(n - 1)]),
         sp500_before = c(NA, sp500_close[1:(n - 1)]),
         ttwo_return  = 100 * (ttwo_close / ttwo_before - 1),
         sp500_return = 100 * (sp500_close / sp500_before - 1),
         adjusted     = ttwo_return - sp500_return)

stock %>%
  select(date, ttwo_return, sp500_return, adjusted) %>%
  head()


# --- Task 6.2 Were the GTA VI news days unusual? ------------------------------

# (a) Ordinary days = all trading days except the five news days
ordinary <- stock %>%
  filter(!is.na(adjusted), !(date %in% events$date))

nrow(ordinary)
mean_ordinary <- mean(ordinary$adjusted)
sd_ordinary   <- sd(ordinary$adjusted)
mean_ordinary
sd_ordinary
mean_ordinary - 1.96 * sd_ordinary     # about 95% of the ordinary days are
mean_ordinary + 1.96 * sd_ordinary     # between these two values

# (b) + (c) News days: returns, z-score and two-sided probability
news_days <- events %>%
  left_join(stock, by = "date") %>%
  mutate(z       = (adjusted - mean_ordinary) / sd_ordinary,
         p_value = ifelse(z < 0, 2 * pnorm(z), 2 * (1 - pnorm(z))),
         unusual = ifelse(p_value < 0.05, "yes", "no")) %>%
  select(news, ttwo_return, sp500_return, adjusted, z, p_value, unusual)
news_days

# (d) Launch day (last row): the whole market fell too, so the fall of 3.7%
#     was not unusual
