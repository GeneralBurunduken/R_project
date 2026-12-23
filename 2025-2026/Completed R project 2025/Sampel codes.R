

############################################################
# Install required packages (only run once)
############################################################

install.packages("readxl")
install.packages("dplyr")
install.packages("ggplot2")

############################################################
# Load the packages
############################################################

library(readxl)   # for reading Excel files
library(dplyr)    # for data wrangling
library(ggplot2)  # for plotting


############################################################
# Task 0 — Load the data
############################################################

flights_data  <- read_excel("...")

############################################################
# Task 1 — Data preparation and missing values
############################################################

str(...  )
summary(...)
colSums(is.na(...))

new_data <- data %>%
  mutate(
    severe_dep_delay = ifelse(..., ..., ...),
    on_time_arrival  = ifelse(..., ..., ...)
  )

nrow(...)

colSums(is.na(...))

n_severe <- sum(... == 1, na.rm = TRUE)
denom_severe <- sum(!is.na(...))
share_severe <- n_severe / denom_severe

stats <- data %>%
  filter(...) %>%
  group_by(...) %>%
  summarise(
    mean_arr   = mean(..., na.rm = TRUE),
    median_arr = median(..., na.rm = TRUE),
    sd_arr     = sd(..., na.rm = TRUE),
    n          = n()
  )

############################################################
# Task 2 — Airline performance
############################################################

flights_with_airlines <- flights_data %>%
  left_join(..., by = "...")

airline_summary <- flights_with_airlines %>%
  group_by(...) %>%
  summarise(
    n_flights      = n(),
    mean_arr_delay = mean(..., na.rm = TRUE),
    share_on_time  = mean(..., na.rm = TRUE)
  ) %>%
  arrange(...)

ggplot(airline_summary,
       aes(x = reorder(..., ...),
           y = ...)) +
  geom_col() +
  coord_flip() +
  labs(
    x = "...",
    y = "...",
    title = "..."
  )

############################################################
# Task 3 — Origin airports
############################################################

new_data <- old_data %>%
  left_join(..., by = c("..." = "..."))

origin_summary <- new_data %>%
  group_by(origin) %>%
  summarise(
    mean_dep_delay   = mean(..., na.rm = TRUE),
    median_dep_delay = median(..., na.rm = TRUE),
    share_severe     = mean(..., na.rm = TRUE),
    n                = n()
  )

# Hint: To display three boxplots side-by-side for JFK, LGA, and EWR,
# you may use:  par(mfrow = c(1, 3))

par(mfrow = c(1, 3))  # 1 row, 3 plots

ggplot(flights_data,
       aes(x = origin, y = ...)) +
  geom_boxplot() +
  labs(
    x = "...",
    y = "...",
    title = "..."
  )

############################################################
# Task 4 — Destination airports and distance
############################################################

flights_with_dest <- flights_data %>%
  left_join(..., by = c("..." = "..."))

dest_summary <- flights_with_dest %>%
  group_by(dest) %>%
  summarise(
    avg_arr_delay = mean(..., na.rm = TRUE),
    avg_distance  = mean(..., na.rm = TRUE),
    n_flights     = n()
  ) %>%
  filter(n_flights >= ...)

ggplot(dest_summary,
       aes(x = ..., y = ..., label = ...)) +
  geom_point() +
  geom_text(vjust = -0.5, size = 3) +
  labs(
    x = "...",
    y = "...",
    title = "...",
    subtitle = "..."
  )

############################################################
# Task 5 — Weather and departure delays
############################################################

new_data <- old_data %>%
  left_join(...,
            by = c(..,.., .....))

new_data <- old_data %>%
  filter(origin == "...",
         month %in% c(..., ...))

cor(...$..., ...$..., use = "complete.obs")


new_data <- old_data %>%
  filter(... < ...) %>%
  group_by(... ) %>%
  summarise(
    mean = mean(..., na.rm = TRUE),
    n          = n()
  )

ggplot(delay_by_wind,
       aes(x = ..., y = ...)) +
  geom_line() +
  geom_point() +
  labs(
    x = "...",
    y = "...",
    title = "..."
  )

############################################################
# Task 6 — Plane characteristics
############################################################

new_data <- old_data %>%
  left_join(..., by = "...")

new_data <- old_data %>%
  rename(... = ...)

new_data <- old_data %>%
  mutate(plane_age = ... - ...) %>%
  filter(...)

cor(...$..., ...$..., use = "complete.obs")

new_data <- old_data %>%
  mutate(
    age_group = case_when(
      ... ~ "...",
      ... ~ "...",
      TRUE ~ "..."
    )
  ) %>%
  group_by(age_group) %>%
  summarise(
    mean_.. = mean(..., na.rm = TRUE),
    n              = n()
  )

############################################################
# Task 7 — Hypothesis test: mean arrival delay = 5 minutes
############################################################

t_test_summary <- t.test(..., mu = ...)

mean(..., na.rm = TRUE)

############################################################
# Task 8 — Hypothesis test: Delta vs United (JFK)
############################################################

new_data <- old_data %>%
  filter(origin == "...",
         carrier %in% c("...", "..."))

# Two-sample t-test: Delta vs United
t_test_summary <- t.test(
  ... ~ ...,
  data        = ...,
  alternative = "...",
  var.equal   = FALSE
)


