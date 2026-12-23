################################################################################
#                                                                              #
#   SEMINAR 2 — The assignment toolkit                                         #
#   Economic Statistics, SSE Riga                                              #
#                                                                              #
#   Length: 90 minutes        Level: you've done Seminar 1                     #
#                                                                              #
#   Seminar 1 gave you select / filter / mutate / arrange / summarise.         #
#   Today covers everything ELSE the R assignment needs:                       #
#     1. Joining (merging) two datasets       -> assignment Tasks 2–6          #
#     2. Missing values (NA)                  -> every task                    #
#     3. Indicator & category variables       -> Tasks 1, 6                    #
#     4. More plots: sorted bars, boxplots,   -> Tasks 2, 3, 4, 5              #
#        line charts                                                           #
#     5. Correlation and t-tests              -> Tasks 5, 6, 7, 8              #
#                                                                              #
#   Data: world_bank.xlsx (same as Seminar 1)                                  #
#                                                                              #
################################################################################

rm(list = ls())

library(readxl)
library(tidyverse)

# Session -> Set Working Directory -> To Source File Location
worldbank_data <- read_excel("world_bank.xlsx")

worldbank_data <- worldbank_data %>%
  mutate(gdp_per_capita = GDP / Population)


# ==============================================================================
# WARM-UP — recap from Seminar 1                                  (~5 min)
# ==============================================================================
# Without looking at Seminar 1: for 2019, find the 5 countries with the
# lowest unemployment. Show Country and Unemployment_Rate only.
# (Solution at the bottom.)




# ==============================================================================
# PART 1 — Joining datasets with left_join()                     (~20 min)
# ==============================================================================

# Real data is often spread over several tables. In the assignment, flights
# only contain airline CODES ("UA"); the full names ("United Air Lines Inc.")
# are in a separate file. A JOIN matches rows using a shared KEY column.

# Here is a small lookup table with each country's World Bank region.
# Notice the key column has a DIFFERENT NAME (country_name vs Country).
regions <- data.frame(
  country_name = c("Argentina", "Australia", "Belgium", "Brazil", "Canada",
                   "China", "Finland", "France", "Germany", "India",
                   "Indonesia", "Italy", "Japan", "South Korea", "Mexico",
                   "Netherlands", "Norway", "Russian Federation",
                   "South Africa", "Sweden", "Thailand", "Turkiye",
                   "United Kingdom", "United States", "Viet Nam"),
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

# left_join(x, y) keeps ALL rows of x and adds matching columns from y.
#   by = c("name in x" = "name in y")
wb_regions <- worldbank_data %>%
  left_join(regions, by = c("Country" = "country_name"))

# ALWAYS check a join:
nrow(worldbank_data)          # rows before
nrow(wb_regions)              # rows after — should be the SAME for a lookup
sum(is.na(wb_regions$Region)) # rows that found no match

wb_regions %>%
  filter(is.na(Region)) %>%
  distinct(Country)
# -> "Korea, Rep." did not match "South Korea". Keys must match EXACTLY
#    (spelling, capitals, spaces). Fix the lookup table and join again:

regions$country_name[regions$country_name == "South Korea"] <- "Korea, Rep."

wb_regions <- worldbank_data %>%
  left_join(regions, by = c("Country" = "country_name"))
sum(is.na(wb_regions$Region))  # now 0

# When the key has the SAME name in both tables, just write by = "key":
#   flights %>% left_join(airlines, by = "carrier")          <- assignment Task 2
# When the names differ:
#   flights %>% left_join(airports, by = c("origin" = "faa")) <- Task 3

# --- Joining on SEVERAL keys --------------------------------------------------
# Sometimes one column isn't enough to identify a row. A country appears
# 11 times (once per year), so we need Country AND Year.
# Imagine labour-market data arrived in a separate file, only from 2015:
labour <- worldbank_data %>%
  filter(Year >= 2015) %>%
  select(Country, Year, Unemployment_Rate, Population)

macro <- worldbank_data %>%
  select(Country, Year, GDP, Population)

macro_labour <- macro %>%
  left_join(labour, by = c("Country", "Year"))   # <- like Task 5 (weather)

head(macro_labour, 12)
# Two things to notice:
# (1) Unemployment_Rate is NA for 2010–2014 — no match, so left_join fills NA.
# (2) Population appears twice: Population.x (from macro) and Population.y
#     (from labour). If a NON-key column exists in both tables, R adds .x / .y.
#     (In the assignment: time_hour.x/.y in Task 5, year.x/.y in Task 6.)

# Fix (2) by renaming / dropping:  rename(new_name = old_name)
macro_labour <- macro_labour %>%
  rename(Population = Population.x) %>%
  select(-Population.y)            # minus sign = drop this column
names(macro_labour)


# ==============================================================================
# PART 2 — Missing values (NA)                                   (~15 min)
# ==============================================================================

# NA = "not available". The flights data has ~42,000 missing arrival delays
# (cancelled flights, missing records) — you MUST handle them.

# 1) How many are missing, per column?
colSums(is.na(macro_labour))

# 2) Most statistics return NA if ANY value is missing:
mean(macro_labour$Unemployment_Rate)                 # NA
mean(macro_labour$Unemployment_Rate, na.rm = TRUE)   # ignores the NAs

# Same inside summarise():
macro_labour %>%
  group_by(Year) %>%
  summarise(
    avg_unemp = mean(Unemployment_Rate, na.rm = TRUE),
    n_rows    = n(),                              # counts ALL rows
    n_valid   = sum(!is.na(Unemployment_Rate))    # counts non-missing only
  )
# Note: mean() of an all-NA group gives NaN ("not a number") — that's fine.

# 3) Drop rows with a missing value in a specific column:
macro_labour_complete <- macro_labour %>%
  filter(!is.na(Unemployment_Rate))     # ! means NOT
nrow(macro_labour_complete)

# WATCH OUT: n() counts every row, including NAs. If you compute a share as
#   sum(x == 1, na.rm = TRUE) / n()
# the missing rows silently count as "no". Use mean(x, na.rm = TRUE) instead
# (see Part 3).


# ==============================================================================
# PART 3 — Indicator and category variables                      (~15 min)
# ==============================================================================

# --- ifelse(condition, value_if_TRUE, value_if_FALSE) -------------------------
wb_regions <- wb_regions %>%
  mutate(high_unemp = ifelse(Unemployment_Rate > 8, 1, 0))

head(wb_regions %>% select(Country, Year, Unemployment_Rate, high_unemp))

# If the condition is NA, ifelse() returns NA — which is exactly what the
# assignment asks for ("missing if the original value is missing"):
ifelse(c(70, 30, NA) > 60, 1, 0)

# The mean of a 0/1 variable is the SHARE of 1s:
mean(wb_regions$high_unemp, na.rm = TRUE)    # share of country-years > 8%

wb_regions %>%
  group_by(Region) %>%
  summarise(share_high_unemp = mean(high_unemp, na.rm = TRUE),
            n = n()) %>%
  arrange(desc(share_high_unemp))

# --- case_when(): more than two categories ------------------------------------
# Conditions are checked TOP TO BOTTOM; the first TRUE wins.
# TRUE ~ "..." at the end catches everything left over.
wb_regions <- wb_regions %>%
  mutate(income_group = case_when(
    gdp_per_capita < 10000  ~ "Lower",
    gdp_per_capita <= 30000 ~ "Middle",
    TRUE                    ~ "High"
  ))

wb_regions %>% count(income_group)    # count() = group_by() + summarise(n())

# Careful: TRUE ~ also catches NA values! If your variable has NAs, either
# filter them out first or write the last condition explicitly, e.g.
#   gdp_per_capita > 30000 ~ "High"     (NAs then stay NA)


# ------------------------------------------------------------------------------
# EXERCISE A (8 min) — solutions at the bottom
# ------------------------------------------------------------------------------
# A1. In wb_regions, create long_life = 1 if Life_Expectancy >= 80, 0 otherwise.
# A2. For each Region, compute the number of rows and the share with long_life.
#     Sort from highest share to lowest.
# A3. Using macro_labour, compute the average unemployment for each Country
#     (ignore the missing years). Which country has the highest?




# ==============================================================================
# PART 4 — More plots                                            (~20 min)
# ==============================================================================

country_summary <- wb_regions %>%
  group_by(Country, Region) %>%
  summarise(avg_unemp    = mean(Unemployment_Rate),
            avg_life_exp = mean(Life_Expectancy),
            avg_gdp_pc   = mean(gdp_per_capita),
            .groups = "drop")

# --- (a) Sorted bar chart with flipped axes -----------------------------------
# reorder(category, value) sorts the bars by value.
# coord_flip() turns it sideways so long names are readable.  <- Task 2
ggplot(country_summary, aes(x = reorder(Country, avg_unemp), y = avg_unemp)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(title = "Average unemployment rate, 2010–2020",
       x = NULL, y = "Unemployment rate (%)") +
  theme_minimal()

# --- (b) Boxplots: compare a distribution across groups -----------------------
# The box = middle 50% of values, the line = median, dots = outliers.  <- Task 3
ggplot(wb_regions, aes(x = Region, y = Life_Expectancy)) +
  geom_boxplot(fill = "lightblue") +
  coord_flip() +
  labs(title = "Life expectancy by region, 2010–2020",
       x = NULL, y = "Life expectancy (years)")

# NOTE on side-by-side plots: par(mfrow = c(1, 3)) — suggested in last year's
# sample code — only works for BASE R plots (plot(), hist(), boxplot()).
# It does NOTHING for ggplot. With ggplot, put the group on the x-axis
# (as above) to get boxplots side by side, or use facet_wrap():
ggplot(wb_regions, aes(x = Unemployment_Rate)) +
  geom_histogram(bins = 15, fill = "grey60") +
  facet_wrap(~ Region) +
  labs(title = "Unemployment distribution by region", x = "Unemployment (%)")

# --- (c) Line chart: how something changes along an ordered x ---------------- <- Task 5
unemp_by_year <- wb_regions %>%
  group_by(Year) %>%
  summarise(avg_unemp = mean(Unemployment_Rate))

ggplot(unemp_by_year, aes(x = Year, y = avg_unemp)) +
  geom_line() +
  geom_point() +
  scale_x_continuous(breaks = 2010:2020) +   # whole years on the axis
  labs(title = "Average unemployment across 25 countries",
       x = "Year", y = "Unemployment rate (%)")

# One line per group: add color = group inside aes()
wb_regions %>%
  group_by(Year, Region) %>%
  summarise(avg_unemp = mean(Unemployment_Rate), .groups = "drop") %>%
  ggplot(aes(x = Year, y = avg_unemp, color = Region)) +
  geom_line() +
  scale_x_continuous(breaks = 2010:2020) +
  labs(title = "Average unemployment by region", y = "Unemployment rate (%)")

# --- Saving a plot for your report --------------------------------------------
# Run the plot first, then:
# ggsave("unemployment_by_region.png", width = 7, height = 4)
# (Or in RStudio's Plots pane: Export -> Save as Image.)


# ==============================================================================
# PART 5 — Correlation and t-tests                               (~15 min)
# ==============================================================================

# --- Correlation: strength of a LINEAR relationship, from -1 to +1 ------------
cor(wb_regions$gdp_per_capita, wb_regions$Life_Expectancy)

# With missing values, tell cor() to use only complete pairs:
cor(macro_labour$GDP, macro_labour$Unemployment_Rate, use = "complete.obs")

# Interpreting: |r| < 0.1 negligible, ~0.3 weak, ~0.5 moderate, > 0.7 strong.
# Correlation is NOT causation, and it misses non-linear patterns —
# always look at a scatter plot too.


# --- One-sample t-test --------------------------------------------------------  <- Task 7
# Question: in 2019, was the average unemployment rate different from 5%?
#   H0: mu = 5      H1: mu != 5
unemp_2019 <- wb_regions %>% filter(Year == 2019)

t.test(unemp_2019$Unemployment_Rate, mu = 5)

# How to read the output:
#   t = ...          the test statistic
#   p-value = ...    if p < 0.05 -> reject H0 at the 5% level
#   mean of x        the sample mean
#   95% conf. int.   if 5 is NOT inside the interval, you reject H0 too


# --- Two-sample t-test: compare two groups ------------------------------------  <- Task 8
# Question: in 2019, was life expectancy HIGHER in Europe & Central Asia
# than in the other regions?
two_groups_2019 <- wb_regions %>%
  filter(Year == 2019) %>%
  mutate(group = ifelse(Region == "Europe & Central Asia", "Europe", "Other"))

# Formula syntax:  outcome ~ group
t.test(Life_Expectancy ~ group,
       data        = two_groups_2019,
       alternative = "greater",      # H1: mean(Europe) - mean(Other) > 0
       var.equal   = FALSE)          # Welch test (don't assume equal variance)

# IMPORTANT — which direction is "greater" / "less"?
# R takes the groups in ALPHABETICAL order: first group minus second group.
# "Europe" comes before "Other", so alternative = "greater" tests
# Europe > Other. Check the line "mean in group Europe ... mean in group Other"
# in the output to confirm the order.
# (In Task 8: "DL" comes before "UA", so H1: mu_DL - mu_UA < 0
#  is alternative = "less".)


# ------------------------------------------------------------------------------
# EXERCISE B — at home (solutions below). This mirrors the assignment.
# ------------------------------------------------------------------------------
# B1. Join `regions` onto worldbank_data. Keep only the year 2020.
# B2. For each Region, compute average unemployment, median unemployment and
#     the number of countries. Sort by average unemployment.
# B3. Make a sorted, flipped bar chart of B2's average unemployment by region.
# B4. Compute the correlation between gdp_per_capita and Unemployment_Rate
#     in 2020. Interpret it in one sentence.
# B5. Test whether the mean unemployment rate in 2020 differs from 6%.
#     Report t, the p-value, the sample mean and your conclusion at 5%.




################################################################################
# SOLUTIONS
################################################################################

# Warm-up
worldbank_data %>%
  filter(Year == 2019) %>%
  arrange(Unemployment_Rate) %>%
  select(Country, Unemployment_Rate) %>%
  head(5)

# A1–A3
wb_regions <- wb_regions %>%
  mutate(long_life = ifelse(Life_Expectancy >= 80, 1, 0))

wb_regions %>%
  group_by(Region) %>%
  summarise(n = n(), share_long_life = mean(long_life, na.rm = TRUE)) %>%
  arrange(desc(share_long_life))

macro_labour %>%
  group_by(Country) %>%
  summarise(avg_unemp = mean(Unemployment_Rate, na.rm = TRUE)) %>%
  arrange(desc(avg_unemp))

# B1–B5
wb_2020 <- worldbank_data %>%
  left_join(regions, by = c("Country" = "country_name")) %>%
  filter(Year == 2020)

region_2020 <- wb_2020 %>%
  group_by(Region) %>%
  summarise(avg_unemp    = mean(Unemployment_Rate),
            median_unemp = median(Unemployment_Rate),
            n_countries  = n()) %>%
  arrange(desc(avg_unemp))
region_2020

ggplot(region_2020, aes(x = reorder(Region, avg_unemp), y = avg_unemp)) +
  geom_col(fill = "darkblue") +
  coord_flip() +
  labs(title = "Average unemployment by region, 2020",
       x = NULL, y = "Unemployment rate (%)")

cor(wb_2020$gdp_per_capita, wb_2020$Unemployment_Rate)
# A negative value means richer countries tended to have lower unemployment
# in 2020; check the size to judge whether the relationship is weak or strong.

t.test(wb_2020$Unemployment_Rate, mu = 6)
