################################################################################
#                                                                              #
#   SEMINAR 2 — TASKS — SOLUTIONS (for instructors)                            #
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

# --- Solution ---
data <- econ %>%
  left_join(health, by = c("Country", "Year"))
nrow(econ); nrow(data)                 # CHECK: both 275

sum(is.na(data$Life_Expectancy))       # CHECK: 75 = 25 countries x 3 years
# Health data starts in 2013, so 2010–2012 find no match -> NA.

data_r <- data %>%
  left_join(regions, by = c("Country" = "country"))

sum(is.na(data_r$Region))              # CHECK: 22 rows (2 countries x 11 years)
data_r %>% filter(is.na(Region)) %>% distinct(Country)
# CHECK: "Russian Federation" and "Viet Nam" — the lookup table says
#        "Russia" and "Vietnam". Keys must match exactly.

regions$country[regions$country == "Russia"]  <- "Russian Federation"
regions$country[regions$country == "Vietnam"] <- "Viet Nam"

data <- data %>%
  left_join(regions, by = c("Country" = "country"))
sum(is.na(data$Region))                # CHECK: 0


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

# --- Solution ---
data <- data %>%
  mutate(gdp_per_capita = GDP / Population,
         long_life      = ifelse(Life_Expectancy >= 80, 1, 0))

sum(is.na(data$long_life))             # CHECK: 75, same as Life_Expectancy

data %>%
  group_by(Region) %>%
  summarise(n_rows      = n(),
            n_valid     = sum(!is.na(long_life)),
            share_right = mean(long_life, na.rm = TRUE),
            share_wrong = sum(long_life == 1, na.rm = TRUE) / n()) %>%
  arrange(desc(share_right))
# CHECK (Europe & Central Asia): share_right ≈ 0.82, share_wrong ≈ 0.60
# share_wrong divides by ALL rows, so the missing 2010–2012 years count as
# "not 80+". share_right only uses years where we actually know the value.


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

# --- Solution ---
data <- data %>%
  mutate(unemp_group = case_when(
    Unemployment_Rate < 5   ~ "Low",
    Unemployment_Rate <= 10 ~ "Medium",
    TRUE                    ~ "High"     # no NAs in unemployment, so safe
  ))

data %>% count(unemp_group)            # CHECK: High 34, Low 106, Medium 135

data %>%
  group_by(unemp_group) %>%
  summarise(avg_gdp_pc    = mean(gdp_per_capita),
            avg_life_exp  = mean(Life_Expectancy, na.rm = TRUE))
# CHECK: High ≈ 16,300 USD / 75.0 years; Low ≈ 29,100 / 78.2;
#        Medium ≈ 35,400 / 79.0
# High-unemployment country-years are clearly poorer and have lower life
# expectancy. But Low is not richer than Medium: the Low group mixes rich
# countries (Japan, Germany) with poorer ones (Thailand, Viet Nam).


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

# --- Solution ---
data %>%
  filter(Year == 2020) %>%
  ggplot(aes(x = reorder(Country, gdp_per_capita), y = gdp_per_capita)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(title = "GDP per capita, 2020", x = NULL, y = "GDP per capita (USD)")

ggplot(data, aes(x = Region, y = Unemployment_Rate)) +
  geom_boxplot(fill = "lightblue") +
  coord_flip() +
  labs(title = "Unemployment by region, 2010–2020",
       x = NULL, y = "Unemployment rate (%)")
# Europe & Central Asia has the widest spread among regions with several
# countries; Sub-Saharan Africa (only South Africa) sits far above the rest.

data %>%
  filter(!is.na(Life_Expectancy)) %>%
  group_by(Year, Region) %>%
  summarise(avg_life_exp = mean(Life_Expectancy), .groups = "drop") %>%
  ggplot(aes(x = Year, y = avg_life_exp, color = Region)) +
  geom_line() +
  geom_point() +
  labs(title = "Average life expectancy by region, 2013–2020",
       x = "Year", y = "Life expectancy (years)")
# Life expectancy rises steadily until 2019, then falls in 2020 (COVID-19)
# in every region except East Asia & Pacific.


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

# --- Solution ---
cor(data$gdp_per_capita, data$Life_Expectancy, use = "complete.obs")
# CHECK: r ≈ 0.75 -> strong positive linear relationship: richer countries
#        tend to have higher life expectancy.

data_2019 <- data %>% filter(Year == 2019)
t.test(data_2019$Life_Expectancy, mu = 78)
# CHECK: mean ≈ 78.7, t ≈ 0.69, p ≈ 0.49 -> fail to reject H0 at 5%.

data_19_20 <- data %>% filter(Year %in% c(2019, 2020))
t.test(Unemployment_Rate ~ Year,
       data        = data_19_20,
       alternative = "less",       # groups in order 2019, 2020:
       var.equal   = FALSE)        # H1: mu_2019 - mu_2020 < 0
# CHECK: means ≈ 6.43 (2019) and 7.37 (2020), t ≈ −0.59, p ≈ 0.28
#        -> fail to reject H0: no significant evidence at 5%.

# 5.4 A paired test (t.test(..., paired = TRUE) on the 2020 − 2019 change
# per country) compares each country with ITSELF. It removes the large
# differences between countries and finds the rise very clearly
# (p ≈ 0.0002 vs 0.28 above).
# Not needed for the assignment — but a good oral-exam style question.
