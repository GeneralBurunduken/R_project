#Clearing the environment
rm(list = ls()) #rm - remove; ls() - list of all objects; list = - tell rm what to remove

#Loading the packages
library(readxl) #load excel library
library(tidyverse) #load table and plot library (ggplot)

#Reading the data from the excel files, they have to be in the same folder as this script
#(Session -> Set Working Directory -> To Source File Location)
survey <- read_excel("gta6_survey_data.xlsx") #reading the data on the random gta players surveyed
wiki   <- read_excel("wikipedia_views_data.xlsx") #reading the data of the wiki page visits
stock  <- read_excel("stock_data.xlsx") #reading the data on stock prices(take two, sony, sp500, ubisoft))
events <- read_excel("events_data.xlsx") #reading data on significant gta release moments

#Examining the data sets
str(survey) #str() - check tables structure
summary(survey) #summary() - gives quick overview on every column (like min, max, median, mean...))
head(wiki) #head() - check the first couple of rows of the table
head(stock) #same head function
events #typing only the name prints it


#TASK 1.1

#PART A
#Number of respondents
nrow(survey) #nrow() - how many rows are there

#Number of missing values in each variable
missing_in_file <- colSums(is.na(survey)) #is.na() - turns the table into true for missing or false; colSums() - adds the values of collumns together
missing_in_file #check which columns have missing values

#PART B
#Number of respondents who report more than 168 hours
sum(survey$hours_week1 > 168, na.rm = TRUE) #$ - take this column; "> 168" - checks every respondent, TRUE if they report more than 168 hours, FALSE if not; sum() - counts the TRUE values, because TRUE is 1 and FALSE is 0; na.rm = TRUE - remove missing values

#Viewing these respondents
survey %>% #"%>%" - translates to "then do this";
  filter(hours_week1 > 168) %>% #filter() - keeps the rows that meet the condition;
  select(respondent_id, platform, hours_week1) #select() - keep only selected columns

#Replacing these values by missing values
survey <- survey %>% #modifying the table
  mutate(hours_week1 = ifelse(hours_week1 > 168, NA, hours_week1)) #mutate()-replaces or adds a column; hours_week1 - column we write; ifelse() - if true do smth, else do smth else;

#Missing values before and after the replacement
missing_after <- colSums(is.na(survey)) #checking na after turning impossible values into na
data.frame(missing_in_file, missing_after) #data.frame() - builds a table; comparing na before and after

#Share of respondents with missing hours
mean(is.na(survey$hours_week1)) #mean()  - when taking true or false values, takes the share of True values

#PART C
#Interpretation: we do not delete these respondents, because only their hours are wrong
#and their other answers are still useful


#TASK 1.2

#Number of respondents in each combination of country and platform
survey %>% count(country, platform) #count(a, b) - takes each combination of a and b, and then shows each count

#Share of respondents who play on PS5 and on Xbox
survey %>% #creating a new column for the share of the dif platforms
  count(platform) %>% #counts for ps5 and xbox
  mutate(share = n / sum(n)) #creating the column with the two dif shares


#TASK 2.1

#PART A
#Creating the price per hour, it is missing if the hours are missing
survey <- survey %>% #modifying the table again; "<-" - saves the result under the name on the left
  mutate(price_per_hour = price_paid_eur / hours_week1) #adding the column of price paid per hour

#PART B
#Mean and median of the price per hour
survey %>% #taking the survey table; there is no "<-", so the result is only printed and not saved
  filter(!is.na(price_per_hour)) %>% #removing people who do not have price per hour
  summarise(n            = n(), #printing the summary for the only the numbers we ask for
            mean_price   = mean(price_per_hour), #the average value
            median_price = median(price_per_hour)) #the middle value

#Histogram of the price per hour
survey %>% #taking the survey table and sending it into the plot
  filter(!is.na(price_per_hour)) %>% #filtering out na values
  ggplot(aes(x = price_per_hour)) + #ggplot() - starts an empty plot; aes() - says where each variable goes; + - adds a new layer
  geom_histogram(binwidth = 2, fill = "steelblue") + #geom_histogram() - counts how many customers are in each bin and draws the bars; binwidth - how wide the bins are; fill - what colour are the bars
  labs(title = "Price per hour of play in the first week", #labs() - the labels of the gragh; title = - text above the plot;
       x = "Euros per hour of play", y = "Number of customers") + #x and y labels
  theme_minimal() #theme_minimal() - just a change in look
ggsave("figure_1.png", width = 7, height = 3.2) #saves a picture of the histogram

#PART C
#Customers who paid more than 50 euros per hour
survey %>% #taking the survey table
  filter(price_per_hour > 50) %>% #leaving only customers who paid more than 50 euros per hour
  summarise(n = n(), max_hours = max(hours_week1)) #taking the summary of only the number and largest number of hours played

#Interpretation: these few customers hardly played, they pull the mean up but not the
#median, so we report the median


#TASK 2.2

#PART A
#Number of answers, number and share of respondents who would recommend the game
n_answers <- sum(!is.na(survey$recommend)) #how many actually answered whether they would recommend the game
n_answers #prints the number
sum(survey$recommend, na.rm = TRUE) #calculates how many recommend by removing na and adding the 1 and 0
p_hat <- mean(survey$recommend, na.rm = TRUE) #the share of people who said yes
p_hat #prints the number

#PART B
#95% confidence interval for the share
se <- sqrt(p_hat * (1 - p_hat) / n_answers) #calculating the standard error; sqrt() - taking the square root
p_hat - 1.96 * se #the lower end of the interval
p_hat + 1.96 * se #the upper end of the interval

#PART C
#Rule of thumb for the normal approximation, should be above 9
n_answers * 0.80 * (1 - 0.80) #a check whether you can use the normal distribution (got to have enough observations))

#Test of H0: p = 0.80 against H1: p < 0.80, z statistic and p-value
z <- (p_hat - 0.80) / sqrt(0.80 * (1 - 0.80) / n_answers) #(distance between our sample and the claim)/(se, if H0 true)
z #printing the z value
pnorm(z) #computes the p value for our z statistic

#Interpretation: the p-value is above 0.05, so we do not reject H0, the share can be 80%


#TASK 3.1

#PART A
#Number of respondents, mean and standard deviation of the hours for each console
hours_table <- survey %>% #hours_table - new table that we make from the survey table
  filter(!is.na(hours_week1)) %>% #filter() - keeps the rows that meet the condition; !is.na() - not missing, so only people who reported their hours
  group_by(platform) %>% #group_by() - splits the table by console (platform), so PS5 and Xbox are calculated separately
  summarise(n          = n(), #summarise() - makes one row of numbers for each console; n() - counts the people
            mean_hours = mean(hours_week1), #mean_hours - the average hours played in the first week
            sd_hours   = sd(hours_week1)) #sd_hours - standard deviation, how much the hours differ from person to person; sd() - calculates it
hours_table #prints the table; PS5 is row 1, Xbox is row 2

#Standard deviations with more decimals
hours_table$sd_hours #$ - take this column; on its own it is printed with more decimals than in the table

#Histograms of the hours, one above the other
survey %>% #taking the survey table and sending it into the plot
  filter(!is.na(hours_week1)) %>% #filtering out people with missing hours
  ggplot(aes(x = hours_week1)) + #ggplot() - starts an empty plot; aes() - puts the hours on the x axis; + - adds a new layer
  geom_histogram(binwidth = 2, fill = "steelblue") + #geom_histogram() - counts how many customers are in each bin and draws the bars; binwidth = 2 - each bar is 2 hours wide; fill - colour of the bars
  facet_wrap(~ platform, ncol = 1) + #facet_wrap() - makes a separate plot for each console; ~ platform - split by console; ncol = 1 - one column, so the plots are one above the other
  labs(title = "Hours played in the first week", #labs() - the labels of the graph; title = - text above the plot
       x = "Hours played", y = "Number of customers") + #x and y labels
  theme_minimal() #theme_minimal() - just a change in look
ggsave("figure_2.png", width = 7, height = 3.8) #ggsave() - saves the last plot as a picture; width and height - size of the picture in inches

#PART B
#F test of the variances, Xbox (row 2) has the bigger variance, so it goes on top
f <- hours_table$sd_hours[2]^2 / hours_table$sd_hours[1]^2 #f - the F statistic, (variance of Xbox)/(variance of PS5); [2] - row 2, Xbox; [1] - row 1, PS5; ^2 - squared, because variance is the standard deviation squared
f #prints the F statistic

#Interpretation: f is bigger than 2.067 (compendium, Table 9b), so we reject H0,
#the variances are different

#PART C
#Two-sided Welch test, because the variances are different
t.test(hours_week1 ~ platform, data = survey, var.equal = FALSE) #t.test() - tests if two means are different; hours_week1 ~ platform - compare the hours by console; data = - which table; var.equal = FALSE - the variances are not equal, so it is the Welch test

#Interpretation: the p-value is above 0.05, so we do not reject H0, the difference between
#the mean hours can be chance


#TASK 3.2

#PART A
#Function for the test of two Poisson rates, H1: rate 1 > rate 2
test_two_rates <- function(count1, count2, time1, time2) { #test_two_rates - the name of our own function; function() - creates it; count1 and count2 - the two counts; time1 and time2 - the two exposure times; { - the function starts
  rate1   <- count1 / time1 #rate1 - count per unit of time in group 1
  rate2   <- count2 / time2 #rate2 - count per unit of time in group 2
  z       <- (rate1 - rate2) / sqrt(rate1 / time1 + rate2 / time2) #z - the z statistic, (difference between the two rates)/(standard error of the difference)
  p_value <- 1 - pnorm(z) #p_value - one-sided p-value; pnorm(z) - probability below z; 1 - pnorm(z) - probability above z, because H1 says that rate 1 is higher
  result  <- data.frame(rate1, rate2, z, p_value) #result - a table with the two rates, z and the p-value; data.frame() - builds a table
  return(result) #return() - the function gives this table back
} #the function ends

#Checking the function with the fire deaths from the lecture (z = 2.80, p-value = 0.003)
test_two_rates(419, 199, 5, 3) #testing our function: 419 deaths in 5 years against 199 deaths in 3 years

#PART B
#Total crashes, total hours and crash rate for each console
crashes <- survey %>% #crashes - new table that we make from the survey table
  filter(!is.na(hours_week1), !is.na(crashes_week1)) %>% #keeps only people who reported both hours and crashes; "," - both conditions have to be true
  group_by(platform) %>% #group_by() - PS5 and Xbox are calculated separately
  summarise(n             = n(), #summarise() - makes one row of numbers for each console; n() - counts the people
            total_crashes = sum(crashes_week1), #total_crashes - all crashes added together
            total_hours   = sum(hours_week1)) %>% #total_hours - all hours added together, this is our exposure time
  mutate(crash_rate = total_crashes / total_hours) #mutate() - adds a column; crash_rate - crashes per hour of play
crashes #prints the table; PS5 is row 1, Xbox is row 2

#Total hours with more decimals
crashes$total_hours #$ - take this column; on its own it is printed with more decimals than in the table

#PART C
#Test if the crash rate is higher on Xbox (row 2) than on PS5 (row 1)
test_two_rates(crashes$total_crashes[2], crashes$total_crashes[1], #using our function; count1 - crashes on Xbox, row [2]; count2 - crashes on PS5, row [1]
               crashes$total_hours[2],   crashes$total_hours[1]) #time1 - hours on Xbox; time2 - hours on PS5

#How many times higher the crash rate on Xbox is
crashes$crash_rate[2] / crashes$crash_rate[1] #(crash rate of Xbox)/(crash rate of PS5)

#Interpretation: the p-value is far below 0.05, so we reject H0, the game crashes more
#often on Xbox


#TASK 4.1

#PART A
#True share, we pretend that the 632 respondents with an answer are all buyers
buyers <- survey %>% filter(!is.na(recommend)) #buyers - new table with only the people who answered recommend (1 = yes, 0 = no); filter(!is.na()) - removes the missing answers
nrow(buyers) #nrow() - how many buyers there are, it should be 632
p_true <- mean(buyers$recommend) #p_true - the true share of people who recommend; mean() - the average of 1 and 0 is the share of 1
p_true #prints the number

#PART B
#Drawing 1,000 surveys of 30 customers with replacement
#set.seed() gives the same random draws every time the script runs
set.seed(2026) #set.seed() - fixes the random numbers, so we get the same surveys every time; 2026 - the number we chose, another number would draw other surveys
shares_30 <- replicate(1000, mean(sample(buyers$recommend, 30, replace = TRUE))) #sample() - draws 30 random answers; replace = TRUE - the same person can be drawn again; mean() - share who recommend in this survey; replicate(1000, ) - does it 1,000 times; shares_30 - the 1,000 shares

#PART C
#Share and 95% confidence interval of each survey, contains_p is 1 if the interval
#contains the true share
surveys_30 <- data.frame(customers = 30, share = shares_30) %>% #surveys_30 - table with one row for each survey; customers - how many people are in the survey; share - the share who recommend
  mutate(se         = sqrt(share * (1 - share) / 30), #mutate() - adds columns; se - standard error of the share in each survey
         ci_low     = share - 1.96 * se, #ci_low - the lower end of the 95% confidence interval; 1.96 - the z value for 95%
         ci_high    = share + 1.96 * se, #ci_high - the upper end of the interval
         contains_p = ifelse(ci_low <= p_true & ci_high >= p_true, 1, 0)) #contains_p - 1 if the true share is inside the interval, 0 if not; ifelse() - if true write 1, else 0; & - both conditions have to be true
head(surveys_30) #head() - shows the first 6 surveys

#PARTS D, E and F are done for 30 and 200 customers together in task 4.2


#TASK 4.2

#PARTS B and C
#The same with surveys of 200 customers
set.seed(2026) #set.seed() - fixes the random numbers again, so we get the same surveys every time
shares_200 <- replicate(1000, mean(sample(buyers$recommend, 200, replace = TRUE))) #shares_200 - the same as shares_30, but each survey draws 200 people

surveys_200 <- data.frame(customers = 200, share = shares_200) %>% #surveys_200 - table with one row for each survey of 200 customers
  mutate(se         = sqrt(share * (1 - share) / 200), #se - standard error of the share, now with 200 people in each survey
         ci_low     = share - 1.96 * se, #ci_low - the lower end of the 95% confidence interval
         ci_high    = share + 1.96 * se, #ci_high - the upper end of the interval
         contains_p = ifelse(ci_low <= p_true & ci_high >= p_true, 1, 0)) #contains_p - 1 if the true share is inside the interval, 0 if not

#Putting the surveys of 30 and 200 customers into one data set
all_surveys <- data.frame(customers  = c(surveys_30$customers, surveys_200$customers), #all_surveys - one table with all 2,000 surveys; c() - puts values one after another, first the surveys of 30, then the surveys of 200
                          share      = c(surveys_30$share, surveys_200$share), #share - the shares of all 2,000 surveys
                          contains_p = c(surveys_30$contains_p, surveys_200$contains_p)) #contains_p - the 1 and 0 of all 2,000 surveys

#PART D
#Histograms of the shares, the red line is the true share
ggplot(all_surveys, aes(x = share)) + #ggplot() - starts an empty plot with the table all_surveys; aes() - puts the share on the x axis; + - adds a new layer
  geom_histogram(binwidth = 1 / 30, fill = "steelblue") + #geom_histogram() - counts how many surveys are in each bin and draws the bars; binwidth = 1 / 30 - one more yes in a survey of 30 changes the share by 1/30
  geom_vline(xintercept = p_true, color = "red") + #geom_vline() - draws a vertical line; xintercept = - where the line stands, at the true share; color = - colour of the line
  facet_wrap(~ customers, ncol = 1) + #facet_wrap() - makes a separate plot for 30 and for 200 customers; ncol = 1 - one above the other
  labs(title = "1,000 surveys of 30 customers and 1,000 surveys of 200 customers", #labs() - the labels of the graph; title = - text above the plot
       x = "Share who would recommend the game", y = "Number of surveys") + #x and y labels
  theme_minimal() #theme_minimal() - just a change in look
ggsave("figure_3.png", width = 7, height = 3.8) #ggsave() - saves the last plot as a picture

#PART E
#Standard deviation of the shares and theoretical standard error
all_surveys %>% #taking the table with all 2,000 surveys
  group_by(customers) %>% #group_by() - surveys of 30 and of 200 are calculated separately
  summarise(sd_share = sd(share)) %>% #sd_share - standard deviation of the 1,000 shares, how much the result changes from survey to survey
  mutate(std_error = sqrt(p_true * (1 - p_true) / customers)) #std_error - the standard error from the lecture formula, it should be almost the same as sd_share

#How many times smaller the standard error is with 200 customers
sqrt(200 / 30) #in the standard error we divide by the square root of n, so with 200 customers it is sqrt(200 / 30) times smaller than with 30

#PART F
#Lowest and highest share, share of intervals that contain the true p, margin of error
all_surveys %>% #taking the table with all 2,000 surveys
  group_by(customers) %>% #group_by() - surveys of 30 and of 200 are calculated separately
  summarise(lowest     = min(share), #lowest - the lowest share in the 1,000 surveys; min() - the smallest value
            highest    = max(share), #highest - the highest share in the 1,000 surveys; max() - the biggest value
            contains_p = mean(contains_p)) %>% #mean() of 1 and 0 - the share of intervals that contain the true share, it should be close to 0.95
  mutate(margin = 1.96 * sqrt(p_true * (1 - p_true) / customers)) #margin - margin of error, 1.96 * standard error

#Rule of thumb for 30 and for 200 customers, should be above 9
30 * p_true * (1 - p_true) #n * p * (1 - p) for 30 customers; it is below 9, so the survey is too small for the normal distribution
200 * p_true * (1 - p_true) #the same for 200 customers; it is above 9, so we can use the normal distribution

#Interpretation: 30 customers are too few for the normal approximation, so fewer than 95%
#of the intervals contain the true share, with 200 customers it is close to 95%


#TASK 5.1

#Adding short names of the five news days
events <- events %>% #modifying the events table
  mutate(news = c("First delay", "Trailer 2", "Second delay", "Reviews", "Launch")) #news - new column with a short name for each news day; c() - puts the five names together, in the same order as the rows

#PART A
#Daily views of the English article on GTA VI
english <- wiki %>% #english - new table that we make from the wiki table
  filter(language == "en", article == "GTA VI") %>% #keeps only the English ("en") article on GTA VI; "==" - is equal to
  arrange(date) #arrange() - sorts the rows by date, the oldest day first
n <- nrow(english) #n - how many days are in the table; nrow() - counts the rows

#Adding up the views by week
#Day 1 is Wednesday 1 January 2025, so days 1-5 are week 0, days 6-12 (Monday to Sunday)
#are week 1, days 13-19 are week 2 and so on
weekly <- english %>% #weekly - new table that we make from the english table
  mutate(day  = 1:n, #day - number of the day; 1:n - all numbers from 1 to n
         week = round((day - 2) / 7)) %>% #week - number of the week; (day - 2) / 7 - is a whole number on Thursdays, the middle of the week; round() - rounds the other days to it, so Monday to Sunday get the same number
  group_by(week) %>% #group_by() - each week is calculated separately
  summarise(first_day    = min(date), #summarise() - makes one row for each week; first_day - the first date of the week; min() - the smallest value
            days         = n(), #days - how many days of this week are in the data; n() - counts the rows
            weekly_views = sum(views)) #weekly_views - all views of the week added together
head(weekly) #head() - shows the first 6 weeks

#The four busiest weeks
weekly %>% arrange(desc(weekly_views)) %>% head(4) #arrange(desc()) - sorts from the most views to the fewest; head(4) - shows only the first 4 rows

#Views in a typical week
median(weekly$weekly_views) #median() - the middle value; the few very busy weeks do not pull it up like the mean

#PART B
#Weekly views on a logarithmic axis, the red lines are the five news days
ggplot(weekly, aes(x = first_day, y = weekly_views)) + #ggplot() - starts an empty plot with the table weekly; aes() - first day of the week on the x axis, views on the y axis; + - adds a new layer
  geom_line(color = "steelblue") + #geom_line() - connects the weeks with a line; color = - colour of the line
  geom_vline(xintercept = events$date, color = "red", linetype = "dashed") + #geom_vline() - draws vertical lines; xintercept = - where they stand, on the dates of the five news days; linetype = "dashed" - broken lines
  scale_y_log10(breaks = c(100000, 1000000), #scale_y_log10() - logarithmic y axis, each step is 10 times more, so we can see both the quiet and the busy weeks; breaks = - which numbers to show on the axis
                labels = c("100,000", "1,000,000")) + #labels = - how these numbers are written
  labs(title = "Weekly views of the English Wikipedia article on GTA VI", #labs() - the labels of the graph; title = - text above the plot
       x = NULL, y = "Views per week (log scale)") + #x = NULL - no label on the x axis; y = - label of the y axis
  theme_minimal() + #theme_minimal() - just a change in look
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) #theme() - changes details of the look; axis.text.x - the dates on the x axis; element_text() - how this text looks; angle = 45 - turns it by 45 degrees; hjust = 1 - the end of each date is at its mark
ggsave("figure_4.png", width = 7, height = 3.2) #ggsave() - saves the last plot as a picture

#PART C
#Views on the day before, views[1:(n - 1)] is the column views moved one row down
english <- english %>% #modifying the english table
  mutate(day_before    = c(NA, views[1:(n - 1)]), #day_before - the views one day earlier; views[1:(n - 1)] - all views except the last one; NA - the first day has no day before; c() - puts them together
         times_as_many = views / day_before) #times_as_many - (views of the day)/(views of the day before)

#Views on the five news days
events %>% #taking the table with the five news days
  left_join(english, by = "date") %>% #left_join() - adds the columns of the english table to the news days; by = "date" - matches the rows with the same date
  select(news, date, day_before, views, times_as_many) #select() - keep only selected columns

#Interpretation: the views jump up on all five news days, the launch attracted the most
#attention


#TASK 5.2

#PART A
#The last 45 days in the file are the 28 days before the launch and the 17 days from the
#launch
launch <- events$date[5] #launch - the launch date; $date - take the date column; [5] - the fifth value

latvian <- wiki %>% #latvian - new table that we make from the wiki table
  filter(language == "lv", article == "GTA VI") %>% #keeps only the Latvian ("lv") article on GTA VI; "==" - is equal to
  arrange(desc(date)) %>% #arrange(desc()) - sorts by date, the newest day first
  head(45) %>% #head(45) - keeps the first 45 rows, which are the last 45 days: 17 from the launch and 28 before it
  mutate(period = ifelse(date < launch, "before", "after")) #period - new column; ifelse() - if the date is earlier than the launch write "before", else write "after"

#Total views, number of days and views per day in each period
latvian_table <- latvian %>% #latvian_table - new table that we make from the latvian table
  group_by(period) %>% #group_by() - days before and after the launch are calculated separately
  summarise(first_day    = min(date), #summarise() - makes one row for each period; first_day - the first date; min() - the smallest value
            last_day     = max(date), #last_day - the last date; max() - the biggest value
            total_views  = sum(views), #total_views - all views of the period added together
            days         = n(), #days - how many days the period has; n() - counts the rows
            mean_per_day = mean(views)) #mean_per_day - the average number of views per day
latvian_table #prints the table; after is row 1, before is row 2

#PART B
#Test if the daily rate is higher after the launch (row 1) than before it (row 2)
test_two_rates(latvian_table$total_views[1], latvian_table$total_views[2], #using our function from task 3.2; count1 - views after the launch, row [1]; count2 - views before it, row [2]
               latvian_table$days[1],        latvian_table$days[2]) #time1 - number of days after the launch; time2 - number of days before it

#How many times higher the daily rate after the launch is
latvian_table$mean_per_day[1] / latvian_table$mean_per_day[2] #(views per day after the launch)/(views per day before it)

#Views on each day from the launch, to see how long the interest lasted
latvian %>% #taking the table with the 45 days
  filter(period == "after") %>% #keeps only the days from the launch on
  arrange(date) %>% #arrange() - sorts by date, the oldest day first
  select(date, views) #select() - keep only the date and the views

#Interpretation: the p-value is far below 0.05, so we reject H0, the daily rate is higher
#after the launch, but the interest lasted only for about two weeks


#TASK 6.1

#Sorting by date
stock <- stock %>% arrange(date) #arrange() - sorts by date, the oldest day first, because each return needs the price of the day before
n <- nrow(stock) #n - how many trading days are in the table; nrow() - counts the rows

#PARTS A and B
#Daily returns in percent and the market-adjusted return, "before" is the closing price
#of the previous trading day
stock <- stock %>% #modifying the stock table
  mutate(ttwo_before  = c(NA, ttwo_close[1:(n - 1)]), #ttwo_before - Take-Two price on the previous trading day; ttwo_close[1:(n - 1)] - all closing prices except the last one; NA - the first day has no day before
         sp500_before = c(NA, sp500_close[1:(n - 1)]), #sp500_before - the same for the S&P 500, which stands for the whole market
         ttwo_return  = 100 * (ttwo_close / ttwo_before - 1), #ttwo_return - by how many percent the Take-Two price changed from the previous trading day; 100 * - turns it into percent
         sp500_return = 100 * (sp500_close / sp500_before - 1), #sp500_return - by how many percent the market changed from the previous trading day
         adjusted     = ttwo_return - sp500_return) #adjusted - Take-Two return minus market return, the part of the move that does not come from the market

stock %>% #taking the stock table
  select(date, ttwo_return, sp500_return, adjusted) %>% #select() - keep only selected columns
  head() #head() - shows the first 6 days


#TASK 6.2

#PART A
#Ordinary days are all trading days except the five news days
ordinary <- stock %>% #ordinary - new table that we make from the stock table
  filter(!is.na(adjusted), !(date %in% events$date)) #!is.na(adjusted) - removes the first day, it has no return; %in% - checks if the date is one of the five news days; ! - not, so the news days are removed
nrow(ordinary) #nrow() - how many ordinary days there are

#Mean and standard deviation of the adjusted return on ordinary days
mean_ordinary <- mean(ordinary$adjusted) #mean_ordinary - the average adjusted return on ordinary days
sd_ordinary   <- sd(ordinary$adjusted) #sd_ordinary - standard deviation, how far the adjusted return usually is from the average
mean_ordinary #prints the average
sd_ordinary #prints the standard deviation

#About 95% of the ordinary days are between these two values
mean_ordinary - 1.96 * sd_ordinary #the lower end; 1.96 - the z value for 95%
mean_ordinary + 1.96 * sd_ordinary #the upper end

#PARTS B and C
#Merging the news days with the stock data, z-score and two-sided probability
news_days <- events %>% #news_days - new table that we make from the events table
  left_join(stock, by = "date") %>% #left_join() - adds the columns of the stock table to the news days; by = "date" - matches the rows with the same date
  mutate(z       = (adjusted - mean_ordinary) / sd_ordinary, #z - how many standard deviations the news day is away from the average ordinary day
         p_value = ifelse(z < 0, 2 * pnorm(z), 2 * (1 - pnorm(z))), #p_value - how likely a move at least this far from the average is on an ordinary day; pnorm(z) - below z, for a negative z; 1 - pnorm(z) - above z, for a positive z; 2 * - because the test is two-sided
         unusual = ifelse(p_value < 0.05, "yes", "no")) #unusual - "yes" if the p-value is below 0.05, else "no"

#Returns on the news days
news_days %>% select(news, date, ttwo_return, sp500_return, adjusted, unusual) #prints the returns of the five news days; select() - keep only selected columns

#z-scores and probabilities of the news days
news_days %>% select(news, adjusted, z, p_value, unusual) #prints the z-scores and p-values of the five news days

#PART D
#Interpretation: the fall on the launch day was not unusual, because the whole market fell
#too and the p-value of the adjusted return is above 0.05
