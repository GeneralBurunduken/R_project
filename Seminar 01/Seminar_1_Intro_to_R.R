################################################################################
#                                                                              #
#   SEMINAR 1 — Getting started with R                                         #
#   Economic Statistics, SSE Riga                                              #
#                                                                              #
#   Length: 90 minutes        Level: complete beginners                        #
#                                                                              #
#   Goal for today: by the end you can open a dataset, pick the rows and       #
#   columns you need, create new variables, and calculate group averages.      #
#   These are the building blocks of every task in the R assignment.           #
#                                                                              #
#   Data: world_bank.csv / world_bank.xlsx                                     #
#         (25 countries, 2010–2020: GDP, population, life expectancy,          #
#          unemployment)                                                       #
#                                                                              #
################################################################################

# HOW TO USE THIS SCRIPT
# - Anything after a # is a comment. R ignores it. Use comments to take notes.
# - Put your cursor on a line and press Ctrl + Enter (Mac: Cmd + Enter)
#   to run it. The result appears in the Console below.
# - Select several lines and press Ctrl + Enter to run them together.
# - Save often (Ctrl + S). Your script is your notes for the assignment.

rm(list = ls())   # clears everything stored in memory, so we start fresh


# ==============================================================================
# PART 1 — R as a calculator and variables                       (~10 min)
# ==============================================================================

2 + 3
10 / 4
2^3            # 2 to the power of 3
sqrt(16)       # square root — sqrt() is a FUNCTION; the input goes in ( )

# A variable stores a value so you can reuse it.
# Read "<-" as "gets": x gets 5.
x <- 5
x
x * 2

gdp        <- 500     # numbers   (numeric)
country    <- "Latvia" # text needs quotation marks  (character)
is_eu      <- TRUE    # TRUE / FALSE  (logical)

class(gdp)
class(country)
class(is_eu)

# R is case-sensitive: Country and country are two different things.
# Try it:  Country   -> Error: object 'Country' not found
# This is the most common error you will see. Check your spelling first!


# ==============================================================================
# PART 2 — Vectors: a column of values                           (~10 min)
# ==============================================================================

# c() combines values into a vector. All values must be the same type.
unemployment <- c(6.5, 7.2, 5.9, 8.1, 6.8)

unemployment[1]       # first element (R starts counting at 1, not 0)
unemployment[2:4]     # elements 2, 3 and 4

# Functions that summarise a vector — you'll use these constantly.
length(unemployment)  # how many values
mean(unemployment)
median(unemployment)
sd(unemployment)      # standard deviation
min(unemployment)
max(unemployment)
round(mean(unemployment), 1)   # functions can be nested

# Comparisons give TRUE / FALSE for each element
unemployment > 7
sum(unemployment > 7)    # TRUE counts as 1, FALSE as 0 -> how many are above 7
mean(unemployment > 7)   # ...and the mean gives the SHARE above 7
# ^ Remember this trick. It is exactly how you compute
#   "the share of flights delayed more than 60 minutes" in the assignment.


# ==============================================================================
# PART 3 — Data frames: R's version of an Excel sheet            (~10 min)
# ==============================================================================

# Each column is a vector (a variable), each row is an observation.
df <- data.frame(
  country    = c("Latvia", "Lithuania", "Estonia"),
  gdp_bn     = c(40, 72, 38),
  population = c(1.9, 2.9, 1.4),
  euro       = c(TRUE, TRUE, TRUE)
)

df
View(df)          # opens a spreadsheet view (capital V!)

df$gdp_bn         # one column, using $  <- the most common way
df[2, ]           # row 2, all columns       [row, column]
df[, "country"]   # all rows, column "country"
df[1, 2]          # row 1, column 2

mean(df$gdp_bn)   # a column is a vector, so vector functions work on it

# Always run these when you open a new dataset:
str(df)           # structure: column names, types, first values
summary(df)       # min / mean / max for numeric columns
head(df)          # first 6 rows
nrow(df)          # number of rows (observations)
names(df)         # column names


# ------------------------------------------------------------------------------
# EXERCISE A (5 min) — solutions at the bottom of the script
# ------------------------------------------------------------------------------
# A1. Create a vector `inflation` with the values 3.1, 2.4, 9.8, 4.0
# A2. What is its mean? How many values are above 3?
# A3. Create a data frame `cities` with columns city ("Riga", "Vilnius",
#     "Tallinn") and population (605, 588, 457).
# A4. Print only the population column, then compute its mean.




# ==============================================================================
# PART 4 — Packages, working directory, importing data           (~10 min)
# ==============================================================================

# PACKAGES add extra functions to R.
# install.packages() downloads a package — do this ONCE per computer.
# library() switches it on — do this EVERY time you open RStudio.

# install.packages("readxl")      # remove the # and run once
# install.packages("tidyverse")   # remove the # and run once (takes a minute)

library(readxl)       # read Excel files
library(tidyverse)    # includes dplyr (data wrangling) and ggplot2 (plots)

# WORKING DIRECTORY = the folder where R looks for files.
getwd()               # where is R looking right now?

# Easiest way: save this script in the SAME folder as the data, then in
# RStudio click:  Session -> Set Working Directory -> To Source File Location
#
# Or type the path yourself. On Windows use FORWARD slashes /  (not \):
# setwd("C:/Users/yourname/Desktop/R seminars")

list.files()          # do you see world_bank.csv in the list? If not, fix the folder.

# Import a CSV file
worldbank_data <- read.csv("world_bank.csv")

# Import an Excel file (same data) — the assignment data is in Excel
worldbank_data <- read_excel("world_bank.xlsx")

# FIRST LOOK — always do this right after importing
str(worldbank_data)
summary(worldbank_data)
head(worldbank_data)
nrow(worldbank_data)
colSums(is.na(worldbank_data))   # missing values per column (none here —
                                 # the flights data has plenty, see Seminar 2)


# ==============================================================================
# PART 5 — dplyr: the five verbs you need                        (~25 min)
# ==============================================================================

# The PIPE  %>%  means "and then". Shortcut: Ctrl + Shift + M
# data %>% do_this() %>% then_this()
# Read each pipeline from top to bottom like a recipe.

# --- select(): keep columns ---------------------------------------------------
worldbank_data %>%
  select(Country, Year, GDP)

# --- filter(): keep rows that meet a condition --------------------------------
worldbank_data %>%
  filter(Year == 2015)               # == means "is equal to" (one = assigns!)

worldbank_data %>%
  filter(Year == 2015, Unemployment_Rate > 8)    # comma = AND

worldbank_data %>%
  filter(Country == "Germany" | Country == "France")   # | = OR

worldbank_data %>%
  filter(Country %in% c("Germany", "France", "Italy")) # cleaner OR for a list

# --- mutate(): create a new column --------------------------------------------
worldbank_data %>%
  mutate(gdp_per_capita = GDP / Population)

# --- arrange(): sort rows -----------------------------------------------------
worldbank_data %>%
  arrange(Unemployment_Rate)         # smallest first

worldbank_data %>%
  arrange(desc(Unemployment_Rate))   # largest first

# --- Putting it together, and SAVING the result with <- -----------------------
# Without <- the result is only printed, not stored!
rich_2015 <- worldbank_data %>%
  filter(Year == 2015) %>%
  mutate(gdp_per_capita = GDP / Population) %>%
  filter(gdp_per_capita > 30000) %>%
  select(Country, gdp_per_capita, Life_Expectancy) %>%
  arrange(desc(gdp_per_capita))

rich_2015


# ==============================================================================
# PART 6 — group_by() + summarise(): statistics by group         (~15 min)
# ==============================================================================

# summarise() collapses many rows into one row of statistics
worldbank_data %>%
  summarise(
    mean_life_exp = mean(Life_Expectancy),
    max_unemp     = max(Unemployment_Rate),
    n             = n()                       # n() counts rows
  )

# group_by() first -> one row of statistics PER GROUP
country_summary <- worldbank_data %>%
  mutate(gdp_per_capita = GDP / Population) %>%
  group_by(Country) %>%
  summarise(
    avg_gdp_pc    = mean(gdp_per_capita),
    avg_unemp     = mean(Unemployment_Rate),
    avg_life_exp  = mean(Life_Expectancy),
    n_years       = n()
  ) %>%
  arrange(desc(avg_gdp_pc))

country_summary

# Statistics by year
worldbank_data %>%
  group_by(Year) %>%
  summarise(avg_unemp = mean(Unemployment_Rate))
# Question: what happens in 2020? Why?

# This pattern — filter -> group_by -> summarise -> arrange — is
# Tasks 2, 3, 4, 5 and 6 of last year's assignment.


# ==============================================================================
# PART 7 — A first plot with ggplot2                             (~10 min)
# ==============================================================================

# Template:  ggplot(data, aes(x = ..., y = ...)) + geom_<type>() + labs(...)
# aes() = which columns go on which axis.  + adds layers.

ggplot(country_summary, aes(x = avg_unemp, y = avg_gdp_pc)) +
  geom_point() +
  labs(title = "GDP per capita vs unemployment, 2010–2020 averages",
       x = "Average unemployment rate (%)",
       y = "Average GDP per capita (USD)")

# Add country labels
ggplot(country_summary, aes(x = avg_unemp, y = avg_gdp_pc, label = Country)) +
  geom_point(color = "steelblue", size = 3) +
  geom_text(vjust = -0.7, size = 3) +
  labs(title = "GDP per capita vs unemployment",
       x = "Average unemployment rate (%)",
       y = "Average GDP per capita (USD)") +
  theme_minimal()

# Bar chart
ggplot(country_summary, aes(x = Country, y = avg_life_exp)) +
  geom_col(fill = "steelblue") +
  labs(title = "Average life expectancy", x = NULL, y = "Years") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
# Messy order? In Seminar 2 we sort the bars and flip the axes.


# ------------------------------------------------------------------------------
# EXERCISE B — at home (solutions below)
# ------------------------------------------------------------------------------
# B1. Keep only the year 2020. Which 3 countries had the highest unemployment?
# B2. Create gdp_per_capita, then find the average GDP per capita
#     for each Year. Did it fall in 2020?
# B3. How many country-years had life expectancy above 80?
#     (Hint: filter() then nrow(), OR summarise(n = sum(Life_Expectancy > 80)))
# B4. Make a scatter plot of Life_Expectancy (y) against gdp_per_capita (x)
#     for 2019 only.




################################################################################
# SOLUTIONS
################################################################################

# A1–A4
inflation <- c(3.1, 2.4, 9.8, 4.0)
mean(inflation)
sum(inflation > 3)
cities <- data.frame(city = c("Riga", "Vilnius", "Tallinn"),
                     population = c(605, 588, 457))
cities$population
mean(cities$population)

# B1
worldbank_data %>%
  filter(Year == 2020) %>%
  arrange(desc(Unemployment_Rate)) %>%
  select(Country, Unemployment_Rate) %>%
  head(3)

# B2
worldbank_data %>%
  mutate(gdp_per_capita = GDP / Population) %>%
  group_by(Year) %>%
  summarise(avg_gdp_pc = mean(gdp_per_capita))

# B3
worldbank_data %>% filter(Life_Expectancy > 80) %>% nrow()
worldbank_data %>% summarise(n = sum(Life_Expectancy > 80))

# B4
worldbank_data %>%
  filter(Year == 2019) %>%
  mutate(gdp_per_capita = GDP / Population) %>%
  ggplot(aes(x = gdp_per_capita, y = Life_Expectancy)) +
  geom_point() +
  labs(title = "Life expectancy vs GDP per capita, 2019",
       x = "GDP per capita (USD)", y = "Life expectancy (years)")
