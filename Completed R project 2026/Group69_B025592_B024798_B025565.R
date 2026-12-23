################################################################################
#                                                                              #
#   R PROJECT 2026 - GTA VI IN THE BALTICS                                     #
#   Economic Statistics, SSE Riga                                              #
#                                                                              #
#   How to run this script in RStudio:                                         #
#   1. Save it in the same folder as the four Excel files.                     #
#   2. Session -> Set Working Directory -> To Source File Location             #
#   3. Select everything (Ctrl + A) and press Ctrl + Enter.                    #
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

# --- 1.1 Missing and impossible values ----------------------------------------

# (a) Number of missing values in each variable
nrow(survey)
colSums(is.na(survey))

# (b) A week has only 168 hours: who reports more?
sum(survey$hours_week1 > 168, na.rm = TRUE)

# (data.frame() at the end shows the numbers with more decimals)
survey %>%
  filter(hours_week1 > 168) %>%
  select(respondent_id, platform, hours_week1, crashes_week1, recommend) %>%
  data.frame()

# Replace these values by missing values
survey <- survey %>%
  mutate(hours_week1 = ifelse(hours_week1 > 168, NA, hours_week1))

sum(is.na(survey$hours_week1))      # missing hours now: 14 + 3 = 17
mean(is.na(survey$hours_week1))     # share of respondents with missing hours

# (c) We do not delete these respondents: only their hours are wrong,
#     their other answers are still useful.


# --- 1.2 Who answered? --------------------------------------------------------

survey %>% count(country, platform)
survey %>% count(country)
survey %>% count(platform)

mean(survey$platform == "PS5")            # share on PS5
mean(survey$platform == "Xbox Series")    # share on Xbox


# ==============================================================================
# Q2 - Good value for 80 euros? Would customers recommend the game?
# ==============================================================================

# --- 2.1 Price per hour of play -----------------------------------------------

# (a) New variable (it is missing if the hours are missing)
survey <- survey %>%
  mutate(price_per_hour = price_paid_eur / hours_week1)

# (b) Mean, median and histogram
sum(!is.na(survey$price_per_hour))     # customers with a price per hour
mean(survey$price_per_hour, na.rm = TRUE)
median(survey$price_per_hour, na.rm = TRUE)
summary(survey$price_per_hour)

survey %>%
  filter(!is.na(price_per_hour)) %>%
  ggplot(aes(x = price_per_hour)) +
  geom_histogram(binwidth = 2, fill = "steelblue") +
  labs(title = "Price per hour of play in the first week",
       x = "Euros per hour of play", y = "Number of customers") +
  theme_minimal()
ggsave("figure_1.png", width = 7, height = 3.2, bg = "white")

# (c) Who are the customers with a very high price per hour?
survey %>%
  filter(price_per_hour > 50) %>%
  summarise(n           = n(),
            max_hours   = max(hours_week1),
            n_recommend = sum(recommend))


# --- 2.2 Would customers recommend the game? ----------------------------------

# (a) Share who would recommend the game
n_answers <- sum(!is.na(survey$recommend))
n_answers
sum(survey$recommend, na.rm = TRUE)
p_hat <- mean(survey$recommend, na.rm = TRUE)
p_hat

# (b) 95% confidence interval: p_hat +/- 1.96 * standard error
se <- sqrt(p_hat * (1 - p_hat) / n_answers)
se
p_hat - 1.96 * se
p_hat + 1.96 * se

# (c) Test H0: p = 0.80 against H1: p < 0.80
n_answers * 0.80 * (1 - 0.80)     # rule of thumb: should be above 9
z <- (p_hat - 0.80) / sqrt(0.80 * (1 - 0.80) / n_answers)
z
pnorm(z)     # p-value: area to the left of z (Table 1 in the compendium)


# ==============================================================================
# Q3 - Do PS5 and Xbox customers have the same experience?
# ==============================================================================

# --- 3.1 Hours played ---------------------------------------------------------

# (a) Number of respondents, mean and standard deviation
survey %>%
  filter(!is.na(hours_week1)) %>%
  group_by(platform) %>%
  summarise(n             = n(),
            mean_hours    = mean(hours_week1),
            sd_hours      = sd(hours_week1),
            max_1_hour    = sum(hours_week1 <= 1),
            over_40_hours = sum(hours_week1 > 40)) %>%
  data.frame()

survey %>%
  filter(!is.na(hours_week1)) %>%
  ggplot(aes(x = hours_week1)) +
  geom_histogram(binwidth = 2, fill = "steelblue") +
  facet_wrap(~ platform, ncol = 1) +      # one above the other
  labs(title = "Hours played in the first week",
       x = "Hours played", y = "Number of customers") +
  theme_minimal()
ggsave("figure_2.png", width = 7, height = 3.8, bg = "white")

# (b) Are the two variances equal? F test, bigger variance (Xbox) on top
ps5  <- survey %>% filter(platform == "PS5")
xbox <- survey %>% filter(platform == "Xbox Series")

f <- sd(xbox$hours_week1, na.rm = TRUE)^2 / sd(ps5$hours_week1, na.rm = TRUE)^2
f     # bigger than 2.067 (Table 9b in the compendium): reject H0

# (c) The variances are different, so we use the Welch test (var.equal = FALSE)
t.test(hours_week1 ~ platform, data = survey, var.equal = FALSE)


# --- 3.2 Crashes --------------------------------------------------------------

# (a) Our own function: test of two Poisson rates, H1: rate 1 > rate 2
test_two_rates <- function(count1, count2, time1, time2) {
  rate1   <- count1 / time1
  rate2   <- count2 / time2
  z       <- (rate1 - rate2) / sqrt(rate1 / time1 + rate2 / time2)
  p_value <- 1 - pnorm(z)
  data.frame(rate1, rate2, z, p_value)     # the last line is the result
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
  mutate(crash_rate      = total_crashes / total_hours,
         hours_per_crash = total_hours / total_crashes)
data.frame(crashes)

# (c) Does the game crash more often on Xbox (row 2) than on PS5 (row 1)?
test_two_rates(crashes$total_crashes[2], crashes$total_crashes[1],
               crashes$total_hours[2],   crashes$total_hours[1])
crashes$crash_rate[2] / crashes$crash_rate[1]     # how many times higher


# ==============================================================================
# Q4 - Is a survey of only 30 customers good enough?
# ==============================================================================

# --- 4.1 Surveys of 30 customers ----------------------------------------------

# (a) We pretend that these 632 customers are all PixelPort buyers
buyers <- survey %>% filter(!is.na(recommend))
nrow(buyers)
p_true <- mean(buyers$recommend)
p_true

# (b) One survey: sample() draws 30 customers with replacement and mean() gives
#     the share who recommend the game. replicate() repeats this 1,000 times.
set.seed(2026)     # gives the same random draws every time
shares_30 <- replicate(1000, mean(sample(buyers$recommend, 30, replace = TRUE)))

# (c) 95% confidence interval of each survey
surveys_30 <- data.frame(share = shares_30) %>%
  mutate(se         = sqrt(share * (1 - share) / 30),
         ci_low     = share - 1.96 * se,
         ci_high    = share + 1.96 * se,
         contains_p = ifelse(ci_low <= p_true & ci_high >= p_true, 1, 0))
head(surveys_30)

# (d) Histogram of the 1,000 shares, the red line is the true p
ggplot(surveys_30, aes(x = share)) +
  geom_histogram(binwidth = 1 / 30, fill = "steelblue") +
  geom_vline(xintercept = p_true, color = "red") +
  scale_x_continuous(breaks = c(0.5, 0.6, 0.7, 0.8, 0.9, 1), limits = c(0.45, 1.05)) +
  labs(title = "1,000 surveys of 30 customers",
       x = "Share who would recommend the game", y = "Number of surveys") +
  theme_minimal()
ggsave("figure_3.png", width = 3.6, height = 2.9, bg = "white")

# (e) Standard deviation of the shares and the theoretical standard error
sd(surveys_30$share)
sqrt(p_true * (1 - p_true) / 30)
1.96 * sqrt(p_true * (1 - p_true) / 30)     # margin of error
min(surveys_30$share)
max(surveys_30$share)

# (f) Share of confidence intervals that contain the true p, rule of thumb
mean(surveys_30$contains_p)
30 * p_true * (1 - p_true)                  # should be above 9

# How many intervals miss the true p, and how many of them lie above it?
sum(surveys_30$contains_p == 0)
sum(surveys_30$ci_low > p_true)


# --- 4.2 Surveys of 200 customers ---------------------------------------------

set.seed(2026)
shares_200 <- replicate(1000, mean(sample(buyers$recommend, 200, replace = TRUE)))

surveys_200 <- data.frame(share = shares_200) %>%
  mutate(se         = sqrt(share * (1 - share) / 200),
         ci_low     = share - 1.96 * se,
         ci_high    = share + 1.96 * se,
         contains_p = ifelse(ci_low <= p_true & ci_high >= p_true, 1, 0))

ggplot(surveys_200, aes(x = share)) +
  geom_histogram(binwidth = 0.02, fill = "steelblue") +
  geom_vline(xintercept = p_true, color = "red") +
  scale_x_continuous(breaks = c(0.5, 0.6, 0.7, 0.8, 0.9, 1), limits = c(0.45, 1.05)) +
  labs(title = "1,000 surveys of 200 customers",
       x = "Share who would recommend the game", y = "Number of surveys") +
  theme_minimal()
ggsave("figure_4.png", width = 3.6, height = 2.9, bg = "white")

sd(surveys_200$share)
sqrt(p_true * (1 - p_true) / 200)
1.96 * sqrt(p_true * (1 - p_true) / 200)    # margin of error
min(surveys_200$share)
max(surveys_200$share)
mean(surveys_200$contains_p)
200 * p_true * (1 - p_true)                 # should be above 9
sqrt(200 / 30)                              # standard error: how many times smaller


# ==============================================================================
# Q5 - How much attention does GTA VI get online?
# ==============================================================================

# --- 5.1 Attention over time --------------------------------------------------

# Short names of the five news days for the plot and the tables
events <- events %>%
  mutate(news = c("First delay", "Trailer 2", "Second delay", "Reviews", "Launch"))

# (a) English article on GTA VI: add up the views by week (week = its Monday)
english <- wiki %>%
  filter(language == "en", article == "GTA VI") %>%
  arrange(date)

weekly <- english %>%
  mutate(week = floor_date(date, "week", week_start = 1)) %>%
  group_by(week) %>%
  summarise(days = n(), weekly_views = sum(views))

weekly %>% arrange(week) %>% head(3)                 # first weeks
weekly %>% arrange(desc(week)) %>% head(3)           # last weeks
weekly %>% arrange(desc(weekly_views)) %>% head(8)   # busiest weeks
median(weekly$weekly_views)     # a typical week

# (b) Weekly views on a log axis with the five news days
ggplot(weekly, aes(x = week, y = weekly_views)) +
  geom_line(color = "steelblue") +
  geom_vline(xintercept = events$date, color = "red", linetype = "dashed") +
  geom_text(data = events, aes(x = date, y = 10000000, label = news),
            angle = 90, hjust = 1, vjust = c(-0.5, 1.3, -0.5, -0.5, 1.3), size = 3) +
  scale_y_log10(breaks = c(100000, 1000000, 10000000),
                labels = c("100,000", "1 million", "10 million")) +
  labs(title = "Weekly views of the English Wikipedia article on GTA VI",
       x = NULL, y = "Views per week (log scale)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
ggsave("figure_5.png", width = 7, height = 3.1, bg = "white")

# (c) Views on each news day and on the two days before.
#     views[1:(n - 1)] is the column "views" moved one row down.
n <- nrow(english)
english <- english %>%
  mutate(two_days_before = c(NA, NA, views[1:(n - 2)]),
         day_before      = c(NA, views[1:(n - 1)]),
         times_as_many   = views / day_before)

events %>%
  left_join(english, by = "date") %>%
  select(news, date, two_days_before, day_before, views, times_as_many) %>%
  data.frame()
# The second delay was announced on 6 November 2025 after the stock market
# closed, so the views already went up on the day before the news day.


# --- 5.2 Did the launch increase attention in Latvian? ------------------------

# (a) The file ends on 5 December 2026, so the last 45 days are the
#     28 days before the launch and the 17 days from the launch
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
            mean_per_day = mean(views),
            sd_per_day   = sd(views),
            poisson_sd   = sqrt(mean(views)))     # Poisson: variance = mean
data.frame(latvian_table)

# (b) Is the daily rate higher after (row 1) than before (row 2) the launch?
test_two_rates(latvian_table$total_views[1], latvian_table$total_views[2],
               latvian_table$days[1],        latvian_table$days[2])
latvian_table$mean_per_day[1] / latvian_table$mean_per_day[2]

# How long did the interest last? Views on each day from the launch
latvian %>%
  filter(period == "after") %>%
  arrange(date) %>%
  select(date, views)


# ==============================================================================
# Q6 - Does GTA VI news move the Take-Two stock?
# ==============================================================================

# --- 6.1 Daily returns --------------------------------------------------------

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
  select(date, ttwo_close, ttwo_return, sp500_return, adjusted) %>%
  head()

# Example for the report: closing prices on the launch day and the day before
stock %>%
  filter(date == launch) %>%
  select(date, ttwo_before, ttwo_close, sp500_before, sp500_close) %>%
  data.frame()


# --- 6.2 Were the GTA VI news days unusual? -----------------------------------

# (a) Ordinary days = all trading days except the five news days
ordinary <- stock %>%
  filter(!is.na(adjusted), !(date %in% events$date))

nrow(ordinary)
mean_ordinary <- mean(ordinary$adjusted)
sd_ordinary   <- sd(ordinary$adjusted)
mean_ordinary
sd_ordinary

# Check of the normal distribution: about 5% of the ordinary days should be
# more than 1.96 standard deviations away from the mean
ordinary <- ordinary %>%
  mutate(z = (adjusted - mean_ordinary) / sd_ordinary)
mean(ordinary$z < -1.96 | ordinary$z > 1.96)
sum(ordinary$z < -3.12 | ordinary$z > 3.12)     # further from the mean than the reviews

# (b) + (c) News days: returns, z-score and two-sided probability
news_days <- events %>%
  left_join(stock, by = "date") %>%
  mutate(z       = (adjusted - mean_ordinary) / sd_ordinary,
         p_value = ifelse(z < 0, 2 * pnorm(z), 2 * (1 - pnorm(z))),
         unusual = ifelse(p_value < 0.05, "yes", "no")) %>%
  select(news, date, ttwo_return, sp500_return, adjusted, z, p_value, unusual)
data.frame(news_days)

# (d) Launch day (last row): the whole market fell too, so the fall of 3.7%
#     was not unusual
