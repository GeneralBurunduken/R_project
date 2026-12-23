#################### "Introduction to R #1" ####################################
################################################################################

rm(list=ls())

# Variables in R ---------------------------------------------------------------

# You can store numbers, text, or logical values (TRUE/FALSE)
x <- 5           # preferred assignment style in R
name = "Alice"   # also valid (but <- is recommended)
y=TRUE

# Use print() or just type the variable name to see its value
x
print(x)
name


# Vectors ----------------------------------------------------------------------

# A vector is a sequence of values (all the same type)
ages <- c(23, 35, 31, 29)

# Access elements by position (indexing starts at 1)
ages[1]       # First element
ages[2:3]     # Elements 2 to 3


# Matrices ---------------------------------------------------------------------

# A matrix is a 2D structure with rows and columns (all same data type)
m <- matrix(1:9, nrow = 3, ncol = 3)
m



# Creation of matrix
data_matrix<-matrix(c(1,2,3,4,5,6),nrow=1,ncol=6)
data_matrix
data_matrix<-matrix(c(1,2,3,4,5,6),nrow=2)
data_matrix
data_matrix<-matrix(c(1,2,3,4,5,6),ncol=2)
data_matrix
data_matrix<-matrix(c(1,2,3,4,5,6),ncol=2,byrow=TRUE)
data_matrix


data_matrix <- matrix(c(720,1200,980,22,43,52),nrow=3)
data_matrix
colnames(data_matrix) <-c("Wage", "Age")
rownames(data_matrix) <- c("Person 1", "Person 2", "Person 3")
data_matrix


# Access elements using [row, column]
data_matrix[1, 2]   # Row 1, Column 2
data_matrix[2, ]    # Entire 2nd row
data_matrix[, 2]    # Entire 3rd column


# Data Frames ------------------------------------------------------------------

# A data frame is like a table (think of Excel spreadsheet in R)
# Each column is a variable (vector), each row an observation.

# Create a simple data frame
df <- data.frame(
  name = c("Alice", "Bob", "Carol"),
  age = c(25, 30, 22),
  passed = c(TRUE, TRUE, FALSE))


# Creation of data frame
name <- c("Mary", "Peter", "John")
surname <- c("Smith", "Johnson", "Jackson")
party <- c("Democrats", "Republicans", "Democrats")
income <- c(150000, 30000, 52000)
age <- c(25,37,51)
man <- c(FALSE, TRUE, TRUE)
education <- c("higher", "primary", "secondary")

data <- data.frame(name, surname, party, income, age,man, education)





# Access elements using [row, column]
df[1, 2]          # Row 1, Column 2
df[2, ]           # All columns from row 2
df[, "name"]      # Entire "name" column
df$name           # Same as above


# Addressing "income" column of the data frame,
# rows 1 to 2
data$income[1:2]

# Output is a numeric vector
class(data$income)
# Can perform mathematical operations
mean(data$income)
sd(data$income)


# Conditional subset of the data frame
# We can define observations when party="Democrats"
data$party=="Democrats"
# This will show all observations when party="Democrats"
data[data$party=="Democrats",]
# Another way to show all observations when party="Democrats"
subset(data,subset = data$party=="Democrats")
# Show all observations for income when party="Democrats" & income>100000
subset(data,subset=data$party=="Democrats" & data$income>100000)



# Viewing and exploring
View(df)          # Opens spreadsheet viewer in RStudio
head(df)          # First 6 rows
tail(df)          # Last 6 rows
str(df)           # Structure (type + preview)
class(df)         # Object type
summary(df)       # Summary statistics
names(df)         # Column names
nrow(df)          # Row count
ncol(df)          # Column count
dim(df)           # Rows, columns


# Practice Exercise ------------------------------------------------------------
# 1. Create a vector of 5 country names.
# 2. Create a 3x3 matrix with values 1 to 9.
# 3. Make a data frame with Country, GDP, Population.
# 4. Access: (a) 2nd element of vector (b) 3rd row of matrix (c) GDP column

countries <- c("Argentina", "Brazil", "Chile", "Peru", "Mexico")
m <- matrix(1:9, 3, 3)
wb <- data.frame(Country = countries[1:3],
                 GDP = c(400, 600, 500),
                 Population = c(45, 210, 19))
countries[2]
m[3, ]
wb$GDP


# Importing Data ---------------------------------------------------------------

# Working directory
getwd()   # check current directory
setwd("/Users/khoali/Library/Mobile Documents/com~apple~CloudDocs/Economics Statistics SSE Riga/R codes")

# Read CSV file
worldbank_data <- read.csv("world_bank.csv",
                           header = TRUE,
                           sep = ",")
head(worldbank_data)


# Importing Excel Files --------------------------------------------------------

# Install and load readxl (only install once)
# install.packages("readxl")
library(readxl)

worldbank_data <- read_excel("world_bank.xlsx",
                             col_names = TRUE,
                             sheet = "Sheet1",
                             range = "A1:F276",
                             na = "NA")

# Save in RData format
save(worldbank_data, file = "world_bank.RData")
load("world_bank.RData")


# Tidyverse and dplyr ----------------------------------------------------------
library(tidyverse)

# select(): choose columns
new_data <- select(worldbank_data, Country, GDP)
str(new_data)

new_data <- select(worldbank_data, 1, 3)
new_data <- select(worldbank_data, 1:3, -2)
new_data <- select(worldbank_data, starts_with("Coun"), starts_with("GD"))
new_data <- select(worldbank_data, ends_with("try"), ends_with("DP"))
new_data <- select(worldbank_data, contains("ountry"), contains("DP"))
str(new_data)

# mutate(): add new variable
new_data <- select(worldbank_data, Country, GDP, Population)
new_data2 <- mutate(new_data, gdp_per_capita = GDP / Population)
new_data3 <- mutate(new_data2, high_gdp = if_else(gdp_per_capita > 30000, TRUE, FALSE))

# Piping with %>%
gdp_per_capita_data <- worldbank_data %>%
  select(Country, GDP, Population) %>%
  mutate(gdp_per_capita = GDP / Population)
str(gdp_per_capita_data)

# filter(): select rows based on conditions
worldbank_data %>% filter(Life_Expectancy > 82) -> new_data
worldbank_data %>% 
  filter((Life_Expectancy > 82 & Life_Expectancy < 88) | Unemployment_Rate > 7) -> new_data

# arrange(): sort data
worldbank_data %>%
  select(Country, Unemployment_Rate) %>%
  arrange(Unemployment_Rate) -> new_data
worldbank_data %>%
  select(Country, Unemployment_Rate) %>%
  arrange(desc(Unemployment_Rate)) -> new_data

# combine multiple arrange criteria
worldbank_data %>%
  select(Country, Unemployment_Rate, Life_Expectancy) %>%
  arrange(desc(Unemployment_Rate), Life_Expectancy) -> new_data

# Advanced filter + mutate + arrange
worldbank_data %>%
  filter(Year == 2015) %>%
  mutate(gdp_per_capita = GDP / Population) %>%
  filter(gdp_per_capita > 30000, Life_Expectancy > 78) %>%
  select(Country, gdp_per_capita, Life_Expectancy, Unemployment_Rate) %>%
  arrange(desc(gdp_per_capita)) -> clean_summary
head(clean_summary, 3)


# Writing Functions ------------------------------------------------------------
compute_gdp_per_capita <- function(gdp, pop) {
  result <- gdp / pop
  return(result)
}
compute_gdp_per_capita(500000000000, 25000000)

add_gdp_per_capita <- function(df) {
  df %>%
    mutate(gdp_per_capita = GDP / Population) -> result
  return(result)
}
new_data <- add_gdp_per_capita(worldbank_data)
head(new_data)


# summarise() and group_by() ---------------------------------------------------
worldbank_data %>%
  summarise(mean_gdp = mean(GDP), max_population = max(Population))

summary_all <- worldbank_data %>%
  select(Year, GDP, Population) %>%
  mutate(gdp_per_capita = GDP / Population) %>%
  summarise(overall_avg_gdp_pc = mean(gdp_per_capita),
            total_population = sum(Population),
            max_gdp = max(GDP))

worldbank_data %>%
  group_by(Country) %>%
  summarise(mean_gdp = mean(GDP))

summary_country <- worldbank_data %>%
  mutate(gdp_per_capita = GDP / Population) %>%
  group_by(Country) %>%
  summarise(avg_gdp_per_capita = mean(gdp_per_capita),
            avg_life_expectancy = mean(Life_Expectancy))
head(summary_country, 2)


# ggplot2 Introduction ---------------------------------------------------------
## ggplot2 is for declarative, layered graphics
## Syntax: ggplot(data, aes(x, y)) + geom_<type>()

# Scatterplot: GDP per capita vs Unemployment Rate
worldbank_data %>%
  mutate(gdp_per_capita = GDP / Population) %>%
  group_by(Country) %>%
  summarise(gdp_per_capita_mean = mean(gdp_per_capita),
            Unemployment_rate_mean = mean(Unemployment_Rate)) %>%
  ggplot(aes(x = Unemployment_rate_mean, y = gdp_per_capita_mean)) +
  geom_point() +
  labs(title = "GDP per capita vs Unemployment Rate (%)",
       x = "Unemployment Rate (%)",
       y = "Average GDP per capita")

# Scatterplot with Country Labels
worldbank_data %>%
  mutate(gdp_per_capita = GDP / Population) %>%
  group_by(Country) %>%
  summarise(gdp_per_capita_mean = mean(gdp_per_capita),
            Unemployment_rate_mean = mean(Unemployment_Rate)) %>%
  ggplot(aes(x = Unemployment_rate_mean, y = gdp_per_capita_mean)) +
  geom_point(color = "steelblue", size = 3) +
  geom_text(aes(label = Country), vjust = -0.5, size = 4) +
  labs(title = "GDP per capita vs Unemployment Rate (%)",
       x = "Unemployment Rate (%)",
       y = "GDP per capita") +
  theme_minimal()

# Histogram
worldbank_data %>%
  mutate(gdp_per_capita = GDP / Population) %>%
  group_by(Country) %>%
  summarise(Unemployment_rate = mean(Unemployment_Rate)) %>%
  ggplot(aes(x = Unemployment_rate)) +
  geom_histogram(aes(y = ..density..)) +
  labs(title = "Unemployment Rate Distribution",
       x = "Unemployment Rate (%)",
       y = "Density")

# Bar Chart
worldbank_data %>%
  mutate(gdp_per_capita = GDP / Population) %>%
  group_by(Country) %>%
  summarise(GDP = mean(gdp_per_capita)) %>%
  ggplot(aes(x = Country, y = GDP)) +
  geom_col(fill = "steelblue") +
  labs(title = "Average GDP per Capita by Country",
       x = "Country",
       y = "GDP per capita") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
