# Loading all the packages that may be needed using pacman
# pacman is a package that can be downloaded to simplify loading and installing additional packages 
pacman::p_load(pacman, dplyr, GGally, ggplot2, ggthemes,
               ggvis, httr, lubridate, plotly, rio, rmarkdown,
               shiny, stringr, tidyr, readxl, gt)

# TASK 1

#reading the flight data from the excel file
flights_data  <- read_excel("C:/Users/karie/Desktop/R_project/flights_data.xlsx")


#viewing the flights data in a spreadsheet
View(flights_data)

#Part 1
#examining the structure of the data set

str(flights_data, vec.len = 0)

#missing values in each variable


missing_tbl <- flights_data %>%
  summarise(across(everything(), ~ sum(is.na(.)), .names = "na_{col}")) %>%
  pivot_longer(everything(), names_to = "column", values_to = "n_missing") %>%
  mutate(column = sub("^na_", "", column),
         n_total = nrow(flights_data),
         pct_missing = 100 * n_missing / n_total) %>%
  arrange(desc(n_missing))


# Build a nicely formatted table
missing_gt <- missing_tbl %>%
  mutate(pct_missing = round(pct_missing, 2)) %>%
  gt() %>%
  tab_header(
    title = md("**Missing Values by Variable**"),
    subtitle = md(paste0("Total rows: ", nrow(flights_data)))
  ) %>%
  fmt_number(columns = c(n_missing, n_total), decimals = 0) %>%
  fmt_number(columns = pct_missing, decimals = 2) %>%
  cols_label(
    column = "Variable",
    n_missing = "Missing (n)",
    n_total = "Total (n)",
    pct_missing = "Missing (%)"
  ) %>%
   data_color(
    columns = pct_missing,
    colors = scales::col_bin(
      palette = c("#2ca25f", "#fee391", "#fb6a4a"),
      bins = c(0, 1, 5, 100) # green: <1%, yellow: 1–5%, red: >5%
    )
  ) %>%
    tab_options(table.font.size = "small")

print(missing_gt)

  
#summary statistics for each numerical variable

num_idx <- sapply(flights_data, is.numeric)
flights_num <- flights_data[, num_idx, drop = FALSE]

desc_stats <- t(sapply(flights_num, function(x) {
  x_no_na <- x[!is.na(x)]
  c(
    n         = length(x_no_na),
    n_missing = sum(is.na(x)),
    mean      = mean(x_no_na),
    sd        = sd(x_no_na),
    min       = min(x_no_na),
    q25       = as.numeric(quantile(x_no_na, 0.25)),
    median    = median(x_no_na),
    q75       = as.numeric(quantile(x_no_na, 0.75)),
    max       = max(x_no_na)
  )
}))

print(desc_stats)


#Part 2
#Creating delay indicators

flights_data <- flights_data %>%
  mutate(
    dep_delay_over_60 = case_when(
      is.na(dep_delay) ~ NA_real_,   # Keep NA if original is missing
      dep_delay > 60 ~ 1,            # 1 if departure delay > 60 min
      TRUE ~ 0                       # 0 otherwise
    ),
    arr_on_time = case_when(
      is.na(arr_delay) ~ NA_real_,   # Keep NA if original is missing
      arr_delay <= 0 ~ 1,            # 1 if arrival delay <= 0 (on time or early)
      TRUE ~ 0                       # 0 otherwise
    )
  )

#Part 3
#Reporting key data set characteristics

#number of observations
 total_number_observations <- nrow(flights_data)
 print(total_number_observations)

#number of missing values#number of missing values#number of missing values
#just check the table made before in part 1

#The number and share of flights where the departure delay exceeds 60 minutes
#number of flights where delay exceeded 60 minutes
big_delay <- sum(flights_data$dep_delay_over_60 == 1, na.rm = TRUE)
print(big_delay)
#share of flights where delay exceeded 60 minutes

dep60_summary <- flights_data %>%
  summarise(
    delay_under_60 = sum(!is.na(`dep_delay`)),
    delay_over60  = sum(`dep_delay` > 60, na.rm = TRUE)
  ) %>%
  mutate(share_over60 = delay_over60 / delay_under_60)

print(dep60_summary)

#Part 4
#Summary statistics for January and July

#new data set with flights from January
flights_data_january <- flights_data[flights_data$month == 1, ]

#new data set with flights from January
flights_data_july <- flights_data[flights_data$month == 7, ]

#summary statistics for January
flights_data_january %>%
  summarise(
        mean_arr   = mean(arr_delay, na.rm = TRUE),
        median_arr = median(arr_delay, na.rm = TRUE),
        sd_arr     = sd(arr_delay, na.rm = TRUE),
        n          = n()
        )
#summary statistics for July
flights_data_july %>%
  summarise(
    mean_arr   = mean(arr_delay, na.rm = TRUE),
    median_arr = median(arr_delay, na.rm = TRUE),
    sd_arr     = sd(arr_delay, na.rm = TRUE),
    n          = n()
  )

#Part 5
#Did July or January have worse arrival performances

#Test statistics
jan_arr <- flights_data_january$arr_delay
jul_arr <- flights_data_july$arr_delay

#Two sided t-test of mean arrival delays
t.test(jan_arr, jul_arr, alternative = "two.sided", var.equal = FALSE, na.rm = TRUE)

#interpretation: the p-value is well under 1% giving strong evidence that January's mean arrival
#delay was lower than July's, meaning that in January flights were more punctual


#TASK 2

#PART 1
#reading the airline data from the excel file
airline_data  <- read_excel("C:/Users/karie/Desktop/R_project/airline_data.xlsx")

View(airline_data)

#Merging both data sets
flights_with_airlines <- flights_data %>%
  left_join(airline_data, by = "carrier") # columns now include: carrier, name

#Part 2
#Computing airline-level performance measures
airline_performance_measure <- flights_with_airlines %>%
  group_by(carrier, name) %>%
  summarise(
    n_flights     = n(),                                  # number of flights
    avg_arr_delay = mean(arr_delay, na.rm = TRUE),        # average arrival delay
    on_time_rate  = mean(arr_on_time == 1, na.rm = TRUE), # proportion on-time arrivals
    .groups = "drop"
  ) %>%
  #Part 3
  #Rank airlines by on-time performance
  arrange(desc(on_time_rate))
  print(airline_performance_measure)

#Part 4
#Drawing the bar chart where the vertical axis shows the airline names and
#the horizontal axis shows the proportion of flights arriving on time
  
ggplot(airline_performance_measure, aes(x = reorder(name, on_time_rate), y = on_time_rate)) +
  geom_col(fill = "#2C7FB8", width = 0.7) +
  coord_flip() +  # flips axes for readability
  scale_y_continuous(labels = scales::percent_format()) +
  labs(title = "On-time Arrival Rate by Airline",
       x = "Airline",
       y = "On-time Rate") +
  theme_minimal()

#Part 5
#Interpretation: Alaska Airlines Inc and Hawaiian Airlines Inc. performed the best while 
# AirTran Airways Corporation and Frontier Airlines Inc. performed the worst

#Scatter plot depicting on-time rates and average arrival delays
ggplot(airline_performance_measure, aes(x = avg_arr_delay, y = on_time_rate)) +
  geom_point() +
  geom_text(aes(label = name), hjust = 0, vjust = 1, size = 3) +
  labs(title = "On-time Rate vs Avg Arrival Delay", x = "Average Arrival Delay (min)", y = "On-time Rate") +
  theme_minimal()

#Scatter plot depicting on-time rates and number of flights
ggplot(airline_performance_measure, aes(x = n_flights, y = on_time_rate)) +
  geom_point() +
  geom_text(aes(label = name), hjust = 0, vjust = 1, size = 3) +
  labs(title = "On-time Rate vs Number of flights", x = "Number of flights", y = "On-time Rate") +
  theme_minimal()



#Interesting findings:
#There seems to be a strong correlation between high on-time rates and average arrival delays
#Though the top two performers have one of the smallest number of flights, there seems to be
# no correlation between number of flights and on-time rate's

#TASK 3

#PART 1
#Reading the airports data from the excel file
airports_data  <- read_excel("C:/Users/karie/Desktop/R_project/airports_data.xlsx")
View(airports_data)

#Merging both data sets
flights_with_airports <- flights_data %>%
  left_join(airports_data, by = c("origin" = "faa"))

#PART 2
#Calculating for three origin airports performance measures
# Restrict to the three NYC airports
nyc_origins <- c("JFK", "LGA", "EWR")

origin_performance <- flights_with_airports %>%
  filter(origin %in% nyc_origins) %>%
  group_by(origin) %>%
  summarise(
    avg_dep_delay   = mean(dep_delay, na.rm = TRUE),
    median_dep_delay= median(dep_delay, na.rm = TRUE),
    share_over_60   = mean(dep_delay_over_60 == 1, na.rm = TRUE),  # proportion
    n               = n(),                                          # total rows
    n_nonmiss_dep   = sum(!is.na(dep_delay)),                       # non-missing dep_delay
    .groups = "drop"
  ) %>%
  arrange(origin)

print(origin_performance)

#PART 3
#Comparing typical typical flight distances across the three airports


flights_nyc <- flights_with_airports %>% filter(origin %in% nyc_origins)

# --- Box plots of distance by origin
ggplot(flights_nyc, aes(x = origin, y = distance, fill = origin)) +
  geom_boxplot(outlier.alpha = 0.4) +
  labs(title = "Flight Distance Distribution by NYC Origin (JFK, LGA, EWR)",
       x = "Origin Airport", y = "Distance (miles)") +
  theme_minimal() +
  theme(legend.position = "none")

#Interpretation:
#Don't know for now
#LGA definitely servers mostly shorter routes since the box is the most narrow and closest to the bottom
#EWR is mostly focused on 1000 - 1400 mile trips but is less focused then LGA and has a much wider range than LGA with a couple of extreme outliars
#JFK has the largest variability, with 50% focused between 500 to 2250 mile trips. JFK is the most focused on longer range flights


#TASK 4


#PART 1
#Merge destination airport information into the flight data
flights_with_dest_info <- flights_data %>%
  left_join(airports_data, by = c("dest" = "faa"))

#PART 2
#Summarising performance by destination airport
destination_performance <- flights_with_dest_info %>%
  group_by(dest) %>%
    summarise(
      avg_arr_delay   = mean(arr_delay, na.rm = TRUE),
      avg_distance    = mean(distance, na.rm = TRUE),
      n_flights       = n(),
      n_nonmiss_arr   = sum(!is.na(arr_delay)),
      .groups = "drop"
    ) %>%
    arrange(dplyr::desc(n_flights))

print(destination_performance)

#PART 3
#Restricting to sufficiently frequent destinations

# Count flights per destination in the merged data set
destination_counts <- flights_with_dest_info %>%
  group_by(dest) %>%
  summarise(n_flights = n(), .groups = "drop")

# Filter to destinations with at least 200 flights
destination_200 <- destination_counts %>%
  filter(n_flights >= 200)

# Restrict the merged data set to these frequent destinations
flights_dest_freq <- flights_with_dest_info %>%
  semi_join(destination_200, by = "dest")

#PART 4
#Creating a scatter plot of distance and delay


#Computing destination-level averages (distance & arrival delay) and counts
destination_summary <- flights_dest_freq %>%
  group_by(dest) %>%
  summarise(
    avg_distance = mean(distance, na.rm = TRUE),
    avg_arr_delay = mean(arr_delay, na.rm = TRUE),
    n_flights    = n(),
    .groups = "drop"
  )

#Keep only those that still have non-missing summaries
destination_summary <- destination_summary %>%
  filter(!is.na(avg_distance), !is.na(avg_arr_delay))

#The scater plot for average distance and average arrival delay
ggplot(destination_summary, aes(x = avg_distance, y = avg_arr_delay, label = dest)) +
  geom_point(color = "#2C7FB8", size = 2.5, alpha = 0.8) +
  # If ggrepel is available, use geom_text_repel for cleaner labels:
  # ggrepel::geom_text_repel(size = 3, max.overlaps = 50, seed = 42) +
  geom_text(vjust = -0.7, size = 3) +  # fallback labels (may overlap)
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
  labs(
    title = "Average Distance vs. Average Arrival Delay (Destinations ≥ 200 flights)",
    x = "Average flight distance (miles)",
    y = "Average arrival delay (minutes)"
  ) +
  theme_minimal(base_size = 12)

#The scater plot for number of flights and average arrival delay
ggplot(destination_summary, aes(x = n_flights, y = avg_arr_delay, label = dest)) +
  geom_point(color = "#2C7FB8", size = 2.5, alpha = 0.8) +
  # If ggrepel is available, use geom_text_repel for cleaner labels:
  # ggrepel::geom_text_repel(size = 3, max.overlaps = 50, seed = 42) +
  geom_text(vjust = -0.7, size = 3) +  # fallback labels (may overlap)
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
  labs(
    title = "Number of flights vs. Average Arrival Delay (Destinations ≥ 200 flights)",
    x = "Number of flights",
    y = "Average arrival delay (minutes)"
  ) +
  theme_minimal(base_size = 12)


View(destination_summary)
#PART 5
#Interpretation:
#There doesn't seem to be any correlation between long-distance flights and average arrival delay.
#Interesting outliers were TUL, OKC and TYS; The average distance was similar to the norm but they had the highest average arrival delay.
#What they also had in common was a small number of flights, leading to a possible conclusion that the flight delays may have happened because of the rarity of the flight


#TASK 5

#PART 1
#Merging flight and weather data

weather_data  <- read_excel("C:/Users/karie/Desktop/R_project/weather_data.xlsx")
flights_data  <- read_excel("C:/Users/karie/Desktop/R_project/flights_data.xlsx")

View(weather_data)

#Merging the data sets
flights_with_weather_info <- flights_data %>%
  left_join(weather_data,
            by = c("origin", "year", "month", "day", "hour"))

#PART 2
#Restricting the sample
flights_weather_jfk_winter <- flights_with_weather_info %>%
  filter(origin == "JFK", month %in% c(1, 2))

#PART 3
#Computing correlations with weather conditions

vars_to_cor <- c("temp", "wind_speed", "precip")

#computing the correlation between the three variables and departure delays
correlation <- sapply(vars_to_cor, function(v) {
  cor(flights_weather_jfk_winter$dep_delay,
      flights_weather_jfk_winter[[v]],
      use = "complete.obs",
      method = "pearson")
})

#making the matrix easier on the eyes
correlation_table <- tibble(
  variable = vars_to_cor,
  correlation_pearson = as.numeric(correlation)
)

print(correlation_table)

#Interpretation
#All three variables showed somewhat of a positive correlation between departure delays
#Wind speed had the lowest correlation, while precipitation had the highest correlation

#Part 4
#Average delay by wind speed

delay_by_wind <- flights_weather_jfk_winter %>%
  # Restrict to reasonable delays
  filter(!is.na(dep_delay), dep_delay < 500) %>%
  # Keep rows with known wind speed
  filter(!is.na(wind_speed)) %>%
  group_by(wind_speed) %>%
  summarise(
    avg_dep_delay = mean(dep_delay, na.rm = TRUE),
    n_flights     = n(),
    .groups = "drop"
  ) %>%
  arrange(wind_speed)

print(delay_by_wind, n = 31)

#PART 5
#plot of delay versus wind speed

ggplot(delay_by_wind, aes(x = wind_speed, y = avg_dep_delay)) +
  geom_line(color = "#2C7FB8", linewidth = 1) +
  geom_point(color = "#2C7FB8", size = 2, alpha = 0.9) +
  # Optional smoothing curve (LOESS) to show trend; remove if not desired
  geom_smooth(method = "loess", formula = y ~ x, color = "#1B4F72", se = TRUE) +
  labs(
    title = "Average Departure Delay vs Wind Speed (JFK, Jan–Feb)",
    x = "Wind speed (mph)",
    y = "Average departure delay (minutes)"
  ) +
  theme_minimal(base_size = 12)

#PART 6
#Interpretation:
#I'll leave this for further thought
#Average departure time changes little with the increase of windspeed, showing weak corrolation between the two factors


#TASK 6


#PART 1
#Merging aircraft information into the flight data

#Reading the data set from the excel file
planes_data <- read_excel("C:/Users/karie/Desktop/R_project/planes_data.xlsx") %>%
  rename(manufacture_year = year) #renaming the year column to avoid two columns with the same name

View(planes_data)

#Merging the data sets
flights_planes <- flights_data %>%
  left_join(planes_data, by = "tailnum")

#PART 2
#Constructing an aircraft age variable

flights_planes <- flights_planes %>%
  mutate(
    aircraft_age = 2013 - manufacture_year
  )

#PART 3
#Restricting the data set

flights_planes_filtered <- flights_planes %>%
  filter(!is.na(aircraft_age), aircraft_age >= 0, aircraft_age <= 40)

#PART 4
#Examining the relationship between aircraft age and arrival delays

#Calculating the correlation between aircraft age and arrival delays
cor_age_arrdelay <- cor(
  flights_planes_filtered$aircraft_age,
  flights_planes_filtered$arr_delay,
  use = "complete.obs",   # ignores rows with NA
  method = "pearson"      # Pearson correlation
)

print(cor_age_arrdelay)
#Interpretation: a weak negative correlation can be observed between aircraft age and arrival delays

#PART 5
#Creating aircraft age groups

flights_planes_filtered <- flights_planes_filtered %>%
  mutate(
    age_group = case_when(
      aircraft_age <= 10 ~ "Young",
      aircraft_age >= 11 & aircraft_age <= 25 ~ "Middle-aged",
      aircraft_age >= 26 & aircraft_age <= 40 ~ "Old",
      TRUE ~ NA_character_
    )
  )

#PART 6 
#Summarizing delay performance by age group

age_group_summary <- flights_planes_filtered %>%
  group_by(age_group) %>%
  summarise(
    avg_arr_delay = mean(arr_delay, na.rm = TRUE),
    n_flights     = n(),
    .groups = "drop"
  )

print(age_group_summary)

#PART 7
#Interpretation:
#Older aircrafts tend to have on average much lower arrival delays than young aircrafts,
#though it is worth noting that there are much fewer flights done by old aircrafts


#TASK 7


#PART 1
#Stating and testing the hypotheses


# Remove missing values
arr_delays <- flights_data$arr_delay[!is.na(flights_data$arr_delay)]

# Perform two-sided t-test
t_test_result <- t.test(arr_delays, mu = 5)

print(t_test_result)

#PART 2
# t = 22.839
# p-value under 1 %
# sample mean arrival delay = 6.8758
# at 95% confidence level, it is very likely that the mean arrival delay is over 5 minutes


#TASK 8

#PART 1
#Preparing the sample

#Departs from JFK and is operated by DL or UA
flights_sample <- flights_data %>%
  filter(origin == "JFK", carrier %in% c("DL", "UA"))

#PART 2
#Stating and testing the hypotheses


# Keep non-missing departure delays
flights_sample_clean <- flights_sample %>%
  filter(!is.na(`dep_delay`))


# Split into DL and UA vectors
dl_dep <- flights_sample_clean %>%
  filter(carrier == "DL") %>%
  pull(`dep_delay`)

ua_dep <- flights_sample_clean %>%
  filter(carrier == "UA") %>%
  pull(`dep_delay`)


# two-sample t-test (one-sided: DL < UA)
tt <- t.test(dl_dep, ua_dep, alternative = "less")

print(tt)

#PART 3
#Reporting results
#Sample mean departure delay for Delta = 8.3495
#Sample mean departure delay for United = 8.035315
# t = 0.54029
# p-value = 0.7055 which is well above 0.05
#Conclusion, at the 95% confidence level, we fail to reject H0 and cannot conclude that Delta has a lower mean than United







