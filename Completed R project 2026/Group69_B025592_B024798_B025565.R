#Clearing the environment
rm(list = ls())

#Loading the packages
library(readxl)
library(tidyverse)

#Reading the data from the excel files, they have to be in the same folder as this script
#(Session -> Set Working Directory -> To Source File Location)
survey <- read_excel("gta6_survey_data.xlsx")
wiki   <- read_excel("wikipedia_views_data.xlsx")
stock  <- read_excel("stock_data.xlsx")
events <- read_excel("events_data.xlsx")

#Examining the data sets
str(survey)
summary(survey)
head(wiki)
head(stock)
events


#TASK 1.1

#PART A
#Number of respondents
nrow(survey)

#Number of missing values in each variable
missing_in_file <- colSums(is.na(survey))
missing_in_file

#PART B
#Number of respondents who report more than 168 hours
sum(survey$hours_week1 > 168, na.rm = TRUE)

#Viewing these respondents
survey %>%
  filter(hours_week1 > 168) %>%
  select(respondent_id, platform, hours_week1)

#Replacing these values by missing values
survey <- survey %>%
  mutate(hours_week1 = ifelse(hours_week1 > 168, NA, hours_week1))

#Missing values before and after the replacement
missing_after <- colSums(is.na(survey))
data.frame(missing_in_file, missing_after)

#Share of respondents with missing hours
mean(is.na(survey$hours_week1))

#PART C
#Interpretation: we do not delete these respondents, because only their hours are wrong
#and their other answers are still useful


#TASK 1.2

#Number of respondents in each combination of country and platform
survey %>% count(country, platform)

#Share of respondents who play on PS5 and on Xbox
survey %>%
  count(platform) %>%
  mutate(share = n / sum(n))


#TASK 2.1

#PART A
#Creating the price per hour, it is missing if the hours are missing
survey <- survey %>%
  mutate(price_per_hour = price_paid_eur / hours_week1)

#PART B
#Mean and median of the price per hour
survey %>%
  filter(!is.na(price_per_hour)) %>%
  summarise(n            = n(),
            mean_price   = mean(price_per_hour),
            median_price = median(price_per_hour))

#Histogram of the price per hour
survey %>%
  filter(!is.na(price_per_hour)) %>%
  ggplot(aes(x = price_per_hour)) +
  geom_histogram(binwidth = 2, fill = "steelblue") +
  labs(title = "Price per hour of play in the first week",
       x = "Euros per hour of play", y = "Number of customers") +
  theme_minimal()
ggsave("figure_1.png", width = 7, height = 3.2)

#PART C
#Customers who paid more than 50 euros per hour
survey %>%
  filter(price_per_hour > 50) %>%
  summarise(n = n(), max_hours = max(hours_week1))

#Interpretation: these few customers hardly played, they pull the mean up but not the
#median, so we report the median


#TASK 2.2

#PART A
#Number of answers, number and share of respondents who would recommend the game
n_answers <- sum(!is.na(survey$recommend))
n_answers
sum(survey$recommend, na.rm = TRUE)
p_hat <- mean(survey$recommend, na.rm = TRUE)
p_hat

#PART B
#95% confidence interval for the share
se <- sqrt(p_hat * (1 - p_hat) / n_answers)
p_hat - 1.96 * se
p_hat + 1.96 * se

#PART C
#Rule of thumb for the normal approximation, should be above 9
n_answers * 0.80 * (1 - 0.80)

#Test of H0: p = 0.80 against H1: p < 0.80, z statistic and p-value
z <- (p_hat - 0.80) / sqrt(0.80 * (1 - 0.80) / n_answers)
z
pnorm(z)

#Interpretation: the p-value is above 0.05, so we do not reject H0, the share can be 80%


#TASK 3.1

#PART A
#Number of respondents, mean and standard deviation of the hours for each console
hours_table <- survey %>%
  filter(!is.na(hours_week1)) %>%
  group_by(platform) %>%
  summarise(n          = n(),
            mean_hours = mean(hours_week1),
            sd_hours   = sd(hours_week1))
hours_table

#Standard deviations with more decimals
hours_table$sd_hours

#Histograms of the hours, one above the other
survey %>%
  filter(!is.na(hours_week1)) %>%
  ggplot(aes(x = hours_week1)) +
  geom_histogram(binwidth = 2, fill = "steelblue") +
  facet_wrap(~ platform, ncol = 1) +
  labs(title = "Hours played in the first week",
       x = "Hours played", y = "Number of customers") +
  theme_minimal()
ggsave("figure_2.png", width = 7, height = 3.8)

#PART B
#F test of the variances, Xbox (row 2) has the bigger variance, so it goes on top
f <- hours_table$sd_hours[2]^2 / hours_table$sd_hours[1]^2
f

#Interpretation: f is bigger than 2.067 (compendium, Table 9b), so we reject H0,
#the variances are different

#PART C
#Two-sided Welch test, because the variances are different
t.test(hours_week1 ~ platform, data = survey, var.equal = FALSE)

#Interpretation: the p-value is above 0.05, so we do not reject H0, the difference between
#the mean hours can be chance


#TASK 3.2

#PART A
#Function for the test of two Poisson rates, H1: rate 1 > rate 2
test_two_rates <- function(count1, count2, time1, time2) {
  rate1   <- count1 / time1
  rate2   <- count2 / time2
  z       <- (rate1 - rate2) / sqrt(rate1 / time1 + rate2 / time2)
  p_value <- 1 - pnorm(z)
  result  <- data.frame(rate1, rate2, z, p_value)
  return(result)
}

#Checking the function with the fire deaths from the lecture (z = 2.80, p-value = 0.003)
test_two_rates(419, 199, 5, 3)

#PART B
#Total crashes, total hours and crash rate for each console
crashes <- survey %>%
  filter(!is.na(hours_week1), !is.na(crashes_week1)) %>%
  group_by(platform) %>%
  summarise(n             = n(),
            total_crashes = sum(crashes_week1),
            total_hours   = sum(hours_week1)) %>%
  mutate(crash_rate = total_crashes / total_hours)
crashes

#Total hours with more decimals
crashes$total_hours

#PART C
#Test if the crash rate is higher on Xbox (row 2) than on PS5 (row 1)
test_two_rates(crashes$total_crashes[2], crashes$total_crashes[1],
               crashes$total_hours[2],   crashes$total_hours[1])

#How many times higher the crash rate on Xbox is
crashes$crash_rate[2] / crashes$crash_rate[1]

#Interpretation: the p-value is far below 0.05, so we reject H0, the game crashes more
#often on Xbox


#TASK 4.1

#PART A
#True share, we pretend that the 632 respondents with an answer are all buyers
buyers <- survey %>% filter(!is.na(recommend))
nrow(buyers)
p_true <- mean(buyers$recommend)
p_true

#PART B
#Drawing 1,000 surveys of 30 customers with replacement
#set.seed() gives the same random draws every time the script runs
set.seed(2026)
shares_30 <- replicate(1000, mean(sample(buyers$recommend, 30, replace = TRUE)))

#PART C
#Share and 95% confidence interval of each survey, contains_p is 1 if the interval
#contains the true share
surveys_30 <- data.frame(customers = 30, share = shares_30) %>%
  mutate(se         = sqrt(share * (1 - share) / 30),
         ci_low     = share - 1.96 * se,
         ci_high    = share + 1.96 * se,
         contains_p = ifelse(ci_low <= p_true & ci_high >= p_true, 1, 0))
head(surveys_30)

#PARTS D, E and F are done for 30 and 200 customers together in task 4.2


#TASK 4.2

#PARTS B and C
#The same with surveys of 200 customers
set.seed(2026)
shares_200 <- replicate(1000, mean(sample(buyers$recommend, 200, replace = TRUE)))

surveys_200 <- data.frame(customers = 200, share = shares_200) %>%
  mutate(se         = sqrt(share * (1 - share) / 200),
         ci_low     = share - 1.96 * se,
         ci_high    = share + 1.96 * se,
         contains_p = ifelse(ci_low <= p_true & ci_high >= p_true, 1, 0))

#Putting the surveys of 30 and 200 customers into one data set
all_surveys <- data.frame(customers  = c(surveys_30$customers, surveys_200$customers),
                          share      = c(surveys_30$share, surveys_200$share),
                          contains_p = c(surveys_30$contains_p, surveys_200$contains_p))

#PART D
#Histograms of the shares, the red line is the true share
ggplot(all_surveys, aes(x = share)) +
  geom_histogram(binwidth = 1 / 30, fill = "steelblue") +
  geom_vline(xintercept = p_true, color = "red") +
  facet_wrap(~ customers, ncol = 1) +
  labs(title = "1,000 surveys of 30 customers and 1,000 surveys of 200 customers",
       x = "Share who would recommend the game", y = "Number of surveys") +
  theme_minimal()
ggsave("figure_3.png", width = 7, height = 3.8)

#PART E
#Standard deviation of the shares and theoretical standard error
all_surveys %>%
  group_by(customers) %>%
  summarise(sd_share = sd(share)) %>%
  mutate(std_error = sqrt(p_true * (1 - p_true) / customers))

#How many times smaller the standard error is with 200 customers
sqrt(200 / 30)

#PART F
#Lowest and highest share, share of intervals that contain the true p, margin of error
all_surveys %>%
  group_by(customers) %>%
  summarise(lowest     = min(share),
            highest    = max(share),
            contains_p = mean(contains_p)) %>%
  mutate(margin = 1.96 * sqrt(p_true * (1 - p_true) / customers))

#Rule of thumb for 30 and for 200 customers, should be above 9
30 * p_true * (1 - p_true)
200 * p_true * (1 - p_true)

#Interpretation: 30 customers are too few for the normal approximation, so fewer than 95%
#of the intervals contain the true share, with 200 customers it is close to 95%


#TASK 5.1

#Adding short names of the five news days
events <- events %>%
  mutate(news = c("First delay", "Trailer 2", "Second delay", "Reviews", "Launch"))

#PART A
#Daily views of the English article on GTA VI
english <- wiki %>%
  filter(language == "en", article == "GTA VI") %>%
  arrange(date)
n <- nrow(english)

#Adding up the views by week
#Day 1 is Wednesday 1 January 2025, so days 1-5 are week 0, days 6-12 (Monday to Sunday)
#are week 1, days 13-19 are week 2 and so on
weekly <- english %>%
  mutate(day  = 1:n,
         week = round((day - 2) / 7)) %>%
  group_by(week) %>%
  summarise(first_day    = min(date),
            days         = n(),
            weekly_views = sum(views))
head(weekly)

#The four busiest weeks
weekly %>% arrange(desc(weekly_views)) %>% head(4)

#Views in a typical week
median(weekly$weekly_views)

#PART B
#Weekly views on a logarithmic axis, the red lines are the five news days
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

#PART C
#Views on the day before, views[1:(n - 1)] is the column views moved one row down
english <- english %>%
  mutate(day_before    = c(NA, views[1:(n - 1)]),
         times_as_many = views / day_before)

#Views on the five news days
events %>%
  left_join(english, by = "date") %>%
  select(news, date, day_before, views, times_as_many)

#Interpretation: the views jump up on all five news days, the launch attracted the most
#attention


#TASK 5.2

#PART A
#The last 45 days in the file are the 28 days before the launch and the 17 days from the
#launch
launch <- events$date[5]

latvian <- wiki %>%
  filter(language == "lv", article == "GTA VI") %>%
  arrange(desc(date)) %>%
  head(45) %>%
  mutate(period = ifelse(date < launch, "before", "after"))

#Total views, number of days and views per day in each period
latvian_table <- latvian %>%
  group_by(period) %>%
  summarise(first_day    = min(date),
            last_day     = max(date),
            total_views  = sum(views),
            days         = n(),
            mean_per_day = mean(views))
latvian_table

#PART B
#Test if the daily rate is higher after the launch (row 1) than before it (row 2)
test_two_rates(latvian_table$total_views[1], latvian_table$total_views[2],
               latvian_table$days[1],        latvian_table$days[2])

#How many times higher the daily rate after the launch is
latvian_table$mean_per_day[1] / latvian_table$mean_per_day[2]

#Views on each day from the launch, to see how long the interest lasted
latvian %>%
  filter(period == "after") %>%
  arrange(date) %>%
  select(date, views)

#Interpretation: the p-value is far below 0.05, so we reject H0, the daily rate is higher
#after the launch, but the interest lasted only for about two weeks


#TASK 6.1

#Sorting by date
stock <- stock %>% arrange(date)
n <- nrow(stock)

#PARTS A and B
#Daily returns in percent and the market-adjusted return, "before" is the closing price
#of the previous trading day
stock <- stock %>%
  mutate(ttwo_before  = c(NA, ttwo_close[1:(n - 1)]),
         sp500_before = c(NA, sp500_close[1:(n - 1)]),
         ttwo_return  = 100 * (ttwo_close / ttwo_before - 1),
         sp500_return = 100 * (sp500_close / sp500_before - 1),
         adjusted     = ttwo_return - sp500_return)

stock %>%
  select(date, ttwo_return, sp500_return, adjusted) %>%
  head()


#TASK 6.2

#PART A
#Ordinary days are all trading days except the five news days
ordinary <- stock %>%
  filter(!is.na(adjusted), !(date %in% events$date))
nrow(ordinary)

#Mean and standard deviation of the adjusted return on ordinary days
mean_ordinary <- mean(ordinary$adjusted)
sd_ordinary   <- sd(ordinary$adjusted)
mean_ordinary
sd_ordinary

#About 95% of the ordinary days are between these two values
mean_ordinary - 1.96 * sd_ordinary
mean_ordinary + 1.96 * sd_ordinary

#PARTS B and C
#Merging the news days with the stock data, z-score and two-sided probability
news_days <- events %>%
  left_join(stock, by = "date") %>%
  mutate(z       = (adjusted - mean_ordinary) / sd_ordinary,
         p_value = ifelse(z < 0, 2 * pnorm(z), 2 * (1 - pnorm(z))),
         unusual = ifelse(p_value < 0.05, "yes", "no"))

#Returns on the news days
news_days %>% select(news, date, ttwo_return, sp500_return, adjusted, unusual)

#z-scores and probabilities of the news days
news_days %>% select(news, adjusted, z, p_value, unusual)

#PART D
#Interpretation: the fall on the launch day was not unusual, because the whole market fell
#too and the p-value of the adjusted return is above 0.05
