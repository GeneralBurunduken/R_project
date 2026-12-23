#
# Task 1

# Create a data frame called `employees` with the following information:
# 
# | name   | department | salary | age | full_time |
# |--------|-------------|--------|-----|-----------|
# | Alice  | HR          | 45000  | 28  | TRUE      |
# | Bob    | IT          | 52000  | 35  | TRUE      |
# | Carol  | Finance     | 39000  | 25  | FALSE     |
# | David  | IT          | 61000  | 41  | TRUE      |
#
# Then answer the following questions:

# 1. Show only the names of employees in the IT department.
# 2. Calculate the average salary of employees who are full-time.
# 3. Add a new column `salary_k` that shows salary in thousands (salary/1000).
# 4. Sort the data frame by age (youngest to oldest).




# Task 2

# 1) Start from worldbank_data.
#    Keep only: Country, Year, GDP, Population, Life_Expectancy, Unemployment_Rate.

# 2) Restrict to Year == 2015.

# 3) Create a new column gdp_per_capita = GDP / Population.

# 4) Create a logical column high_income that is TRUE if gdp_per_capita > 30000, FALSE otherwise.

# 5) Keep only countries with BOTH:
#       - high_income == TRUE
#       - Life_Expectancy > 78

# 6) Keep only columns: Country, gdp_per_capita, Life_Expectancy, Unemployment_Rate.

# 7) Sort the result by gdp_per_capita from highest to lowest.
#    Call the final data frame prosperity_2015.








# Task 3

factory_data <- tibble(
  Factory = c("A","A","B","B","C","C"),
  Output = c(52000, 54000, 60000, 65000, 48000, 52000),
  Workers = c(110, 115, 140, 145, 90, 95)
)


# (a) Write a function called compute_output_per_worker(output, workers)
#     that returns output per worker.

# (b) Use mutate() to create a new column "output_per_worker"
#     in factory_data using your function.

# (c) Using group_by() and summarise(), find for each Factory:
#       - avg_output_per_worker
#       - max_output

# (d) Arrange the summary so that the most productive factories
#     (by average output per worker) appear first.





# Task 4

# Step 1: Prepare summary data
worldbank_summary <- worldbank_data %>%
  mutate(gdp_per_capita = GDP / Population) %>%
  group_by(Country) %>%
  summarise(
    avg_gdp_per_capita = mean(gdp_per_capita),
    avg_unemployment = mean(Unemployment_Rate),
    avg_life_exp = mean(Life_Expectancy)
  )

# (a) Make a scatter plot showing the relationship between
#     average unemployment and average GDP per capita.

#     Hints:
#     - Use ggplot(worldbank_summary, aes(...))
#     - Add points with geom_point()
#     - Add informative axis labels and a title.

# (b) Make a histogram showing the distribution of
#     average life expectancy across countries.

#     Hints:
#     - Use geom_histogram()
#     - Set the fill color (e.g., "skyblue")
#     - Label the x-axis “Life Expectancy”.

# (c) Make a bar chart comparing average GDP per capita by country.
#     Show countries on the x-axis and GDP per capita on the y-axis.

#     Hints:
#     - Use geom_col()
#     - Rotate country names using:
#         theme(axis.text.x = element_text(angle = 45, hjust = 1))

