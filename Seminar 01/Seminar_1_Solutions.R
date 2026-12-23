################################################################################
#                                                                              #
#   SEMINAR 1 — TASKS — SOLUTIONS (for instructors)                            #
#   Economic Statistics, SSE Riga                                              #
#                                                                              #
#   Work in pairs. Write your code under each question.                       #
#   Data: world_bank.xlsx (save it in the same folder as this script, then    #
#   Session -> Set Working Directory -> To Source File Location)               #
#                                                                              #
################################################################################

rm(list = ls())
library(readxl)
library(tidyverse)


# ==============================================================================
# TASK 1 — Data frames (warm-up, no dataset needed)
# ==============================================================================
# Create a data frame called `results` with this (made-up) course data:
#
# | student | programme | exam | homework |
# |---------|-----------|------|----------|
# | Ana     | Economics |  78  |    85    |
# | Ben     | Finance   |  54  |    70    |
# | Chloe   | Economics |  91  |    88    |
# | Dan     | Finance   |  66  |    40    |
# | Eva     | Economics |  45  |    65    |
#
# 1.1 Print only the exam column, and compute the average exam score.
# 1.2 Show only the students in the Finance programme.
# 1.3 Add a column `final` = 0.7 * exam + 0.3 * homework.
# 1.4 Add a column `passed` that is TRUE if final >= 60.
# 1.5 What share of students passed? (Hint: the mean of TRUE/FALSE.)
# 1.6 Sort the data frame from highest to lowest final grade.

# --- Solution ---
results <- data.frame(
  student   = c("Ana", "Ben", "Chloe", "Dan", "Eva"),
  programme = c("Economics", "Finance", "Economics", "Finance", "Economics"),
  exam      = c(78, 54, 91, 66, 45),
  homework  = c(85, 70, 88, 40, 65)
)

results$exam
mean(results$exam)                     # CHECK: 66.8

results %>% filter(programme == "Finance")

results <- results %>%
  mutate(final  = 0.7 * exam + 0.3 * homework,
         passed = final >= 60)

mean(results$passed)                   # CHECK: 0.4 (only Ana and Chloe; Ben just misses with 58.8)

results %>% arrange(desc(final))


# ==============================================================================
# TASK 2 — Import and first look
# ==============================================================================
# 2.1 Import world_bank.xlsx into an object called `wb`.
# 2.2 How many rows and columns does it have?
# 2.3 How many different countries are there? Which years are covered?
#     (Hints: n_distinct(), range())
# 2.4 Are there any missing values?
# 2.5 Using summary(): what is the highest unemployment rate in the data?

# --- Solution ---
wb <- read_excel("world_bank.xlsx")

dim(wb)                                # CHECK: 275 rows, 6 columns
n_distinct(wb$Country)                 # CHECK: 25 countries
range(wb$Year)                         # CHECK: 2010 to 2020
colSums(is.na(wb))                     # CHECK: no missing values
summary(wb)                            # CHECK: max unemployment ≈ 29.2


# ==============================================================================
# TASK 3 — Filter, mutate, arrange
# ==============================================================================
# Build ONE pipeline (%>%) that:
#   a) keeps only the year 2018,
#   b) creates gdp_per_capita = GDP / Population,
#   c) keeps only countries with Life_Expectancy above 80,
#   d) keeps only the columns Country, gdp_per_capita, Life_Expectancy,
#   e) sorts by gdp_per_capita from highest to lowest.
# Save the result as `long_life_2018`.
#
# 3.1 How many countries are in long_life_2018?
# 3.2 Which one has the highest GDP per capita?
# 3.3 Bonus: change the filter so you keep countries with life expectancy
#     above 80 OR unemployment below 3. How many countries now?

# --- Solution ---
long_life_2018 <- wb %>%
  filter(Year == 2018) %>%
  mutate(gdp_per_capita = GDP / Population) %>%
  filter(Life_Expectancy > 80) %>%
  select(Country, gdp_per_capita, Life_Expectancy) %>%
  arrange(desc(gdp_per_capita))

long_life_2018
nrow(long_life_2018)                   # CHECK: 13 countries
# CHECK: highest GDP per capita = Norway

wb %>%
  filter(Year == 2018, Life_Expectancy > 80 | Unemployment_Rate < 3) %>%
  nrow()                               # CHECK: 15 countries


# ==============================================================================
# TASK 4 — group_by and summarise
# ==============================================================================
# 4.1 For each Country, compute:
#       - avg_unemp  = average unemployment rate
#       - min_unemp  = lowest unemployment rate
#       - max_unemp  = highest unemployment rate
#     Sort from highest to lowest average. Which 3 countries are on top?
# 4.2 For each Year, compute:
#       - avg_life_exp   = average life expectancy
#       - n_high_unemp   = the number of countries with unemployment above 10
#     (Hint: sum(Unemployment_Rate > 10))
#     In which year was average life expectancy highest? What happened in 2020?

# --- Solution ---
wb %>%
  group_by(Country) %>%
  summarise(avg_unemp = mean(Unemployment_Rate),
            min_unemp = min(Unemployment_Rate),
            max_unemp = max(Unemployment_Rate)) %>%
  arrange(desc(avg_unemp))
# CHECK: South Africa, Turkiye, Italy

wb %>%
  group_by(Year) %>%
  summarise(avg_life_exp = mean(Life_Expectancy),
            n_high_unemp = sum(Unemployment_Rate > 10))
# CHECK: average life expectancy rises every year to 78.7 in 2019, then
#        drops to 77.9 in 2020 (COVID-19); 4 countries above 10% unemployment
#        in 2020


# ==============================================================================
# TASK 5 — Plots
# ==============================================================================
# 5.1 For 2018, make a scatter plot with gdp_per_capita on the x-axis and
#     Life_Expectancy on the y-axis. Label each point with the country name.
#     Add a title and axis labels.
#     In one sentence: what relationship do you see?
# 5.2 Make a bar chart of the average unemployment rate per country
#     (all years). Rotate the country names so they are readable.

# --- Solution ---
wb %>%
  filter(Year == 2018) %>%
  mutate(gdp_per_capita = GDP / Population) %>%
  ggplot(aes(x = gdp_per_capita, y = Life_Expectancy, label = Country)) +
  geom_point(color = "steelblue") +
  geom_text(vjust = -0.6, size = 3) +
  labs(title = "Life expectancy vs GDP per capita, 2018",
       x = "GDP per capita (USD)", y = "Life expectancy (years)")
# Richer countries tend to live longer, but the curve flattens out:
# above ~40,000 USD extra income adds little life expectancy.

wb %>%
  group_by(Country) %>%
  summarise(avg_unemp = mean(Unemployment_Rate)) %>%
  ggplot(aes(x = Country, y = avg_unemp)) +
  geom_col(fill = "steelblue") +
  labs(title = "Average unemployment rate, 2010–2020",
       x = NULL, y = "Unemployment rate (%)") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
