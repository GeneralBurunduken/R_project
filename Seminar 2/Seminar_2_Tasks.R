################################################################################
#                                                                              #
#   SEMINAR 2 — TASKS                                                          #
#   Economic Statistics, SSE Riga                                              #
#                                                                              #
#   These tasks follow the same steps as the R assignment:                     #
#   join -> handle missing values -> indicators -> summaries -> plots -> tests #
#   Work in pairs. Write your code under each question, and answer the         #
#   "interpret" questions in a comment (#) in one or two sentences.            #
#                                                                              #
#   Data: world_bank.xlsx (same folder as this script)                         #
#                                                                              #
################################################################################

rm(list = ls())
library(readxl)
library(tidyverse)

# ------------------------------------------------------------------------------
# SETUP — run this block as it is. It creates three tables, like the separate
# files you get in the assignment.
# ------------------------------------------------------------------------------
wb <- read_excel("world_bank.xlsx")

# Table 1: economic data, all years 2010–2020
econ <- wb %>%
  select(Country, Year, GDP, Population, Unemployment_Rate)

# Table 2: health data — only available from 2013 onwards
health <- wb %>%
  filter(Year >= 2013) %>%
  select(Country, Year, Life_Expectancy)

# Table 3: region lookup table (typed by hand — check it carefully!)
regions <- data.frame(
  country = c("Argentina", "Australia", "Belgium", "Brazil", "Canada", "China",
              "Finland", "France", "Germany", "India", "Indonesia", "Italy",
              "Japan", "Korea, Rep.", "Mexico", "Netherlands", "Norway",
              "Russia", "South Africa", "Sweden", "Thailand", "Turkiye",
              "United Kingdom", "United States", "Vietnam"),
  Region = c("Latin America", "East Asia & Pacific", "Europe & Central Asia",
             "Latin America", "North America", "East Asia & Pacific",
             "Europe & Central Asia", "Europe & Central Asia",
             "Europe & Central Asia", "South Asia", "East Asia & Pacific",
             "Europe & Central Asia", "East Asia & Pacific",
             "East Asia & Pacific", "Latin America", "Europe & Central Asia",
             "Europe & Central Asia", "Europe & Central Asia",
             "Sub-Saharan Africa", "Europe & Central Asia",
             "East Asia & Pacific", "Europe & Central Asia",
             "Europe & Central Asia", "North America", "East Asia & Pacific")
)


# ==============================================================================
# TASK 1 — Joining the tables
# ==============================================================================
# 1.1 Join `health` onto `econ` using BOTH Country and Year. Call it `data`.
#     Check: does `data` have the same number of rows as `econ`?
# 1.2 How many values of Life_Expectancy are missing in `data`? Why?
# 1.3 Now join `regions` onto `data`. The key column is called Country in
#     `data` but country in `regions`.
# 1.4 How many rows have a missing Region? Which countries did not match,
#     and why? (Hint: filter(is.na(Region)) then distinct(Country))
# 1.5 Fix the spelling in `regions` so it matches the World Bank names, and
#     redo the join. Confirm that no Region is missing.









# ==============================================================================
# TASK 2 — Missing values and indicators
# ==============================================================================
# 2.1 Create gdp_per_capita = GDP / Population.
# 2.2 Create an indicator long_life = 1 if Life_Expectancy >= 80, 0 otherwise.
#     It must stay NA when Life_Expectancy is NA. Check that it does.
# 2.3 For each Region, compute:
#       - n_rows      = number of rows
#       - n_valid     = number of rows where long_life is not missing
#       - share_right = mean(long_life, na.rm = TRUE)
#       - share_wrong = sum(long_life == 1, na.rm = TRUE) / n()
# 2.4 Interpret: why are share_right and share_wrong different? Which one
#     answers "what share of country-years have life expectancy of 80+"?









# ==============================================================================
# TASK 3 — Categories with case_when
# ==============================================================================
# 3.1 Create unemp_group:
#       "Low"    if Unemployment_Rate < 5
#       "Medium" if Unemployment_Rate is 5 to 10
#       "High"   if Unemployment_Rate > 10
# 3.2 How many country-years are in each group?
# 3.3 For each group, compute the average gdp_per_capita and the average
#     life expectancy (careful with NAs!). Interpret in one sentence.









# ==============================================================================
# TASK 4 — Plots
# ==============================================================================
# 4.1 For 2020 only: a bar chart of gdp_per_capita by country, SORTED from
#     highest to lowest, with the axes flipped so names are readable.
# 4.2 A boxplot of Unemployment_Rate by Region (all years). Which region has
#     the widest spread? Which region looks like an outlier?
# 4.3 A line chart of average life expectancy per Year, one line per Region,
#     for the years where life expectancy is available.
#     Interpret: what happens in 2020?









# ==============================================================================
# TASK 5 — Correlation and hypothesis tests
# ==============================================================================
# 5.1 Compute the correlation between gdp_per_capita and Life_Expectancy.
#     (Remember the missing values.) Interpret its sign and size.
# 5.2 One-sample t-test. Using 2019 data only, test whether the mean life
#     expectancy differs from 78 years.
#       H0: mu = 78     H1: mu != 78
#     Report the test statistic, p-value, sample mean and your conclusion
#     at the 5% level.
# 5.3 Two-sample t-test. Was unemployment HIGHER in 2020 than in 2019?
#     Keep only the years 2019 and 2020 and test
#       H0: mu_2019 - mu_2020 = 0     H1: mu_2019 - mu_2020 < 0
#     Which `alternative` do you need, and why?
#     Report both sample means, t, the p-value and your conclusion.
# 5.4 Bonus discussion: the 2019 and 2020 observations are the SAME 25
#     countries. Why might that matter for the test in 5.3?







