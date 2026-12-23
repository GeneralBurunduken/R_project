# =====================================================================
# Comparing the Binomial and Hypergeometric Distributions
# =====================================================================

# --- Step 0. Clear the workspace -------------------------------------
# This removes all variables, plots, and objects from memory
rm(list = ls())      # remove all objects from the environment
graphics.off()       # close all open plots
cat("\014")          # clear the console (optional, works in RStudio)

# --- Step 1. Install required packages (only if needed) ---------------
# The code below checks if the packages are already installed;
# if not, it installs them automatically.

if (!require(ggplot2)) install.packages("ggplot2")
if (!require(gridExtra)) install.packages("gridExtra")

# --- Step 2. Load the libraries --------------------------------------
library(ggplot2)     # for plotting
library(gridExtra)   # for arranging multiple plots in a grid

# --- Step 3. Set key parameters --------------------------------------
n <- 5      # sample size (number of draws)
p <- 0.6    # probability of success

# Possible x values: number of successes in a sample of size n
x_vals <- 0:n

# Population sizes to compare (for Hypergeometric)
N_values <- c(5, 10, 20, 40, 200, 500)

# --- Step 4. Define a function to make one comparison plot -----------

plot_one <- function(N) {
  # Choose number of "successes" in population so that K/N ≈ p
  K <- round(p * N)
  
  # Compute PMFs (probability mass functions)
  hyper_pmf <- dhyper(x_vals, m = K, n = N - K, k = n)     # without replacement
  binom_pmf <- dbinom(x_vals, size = n, prob = p)          # with replacement
  
  # --- Step 4. Combine both distributions into one data frame for plotting ----
  
  # We combine the Hypergeometric and Binomial probabilities into a single table (data frame)
  # so that ggplot can plot them together on the same graph.
  
  df <- data.frame(
    
    # Convert x-values to a categorical (factor) variable.
    # This ensures that ggplot treats each number of successes (0, 1, 2, …) 
    # as a separate category on the x-axis, and keeps them in numeric order.
    x = factor(x_vals, levels = x_vals),
    
    # Combine the probabilities from both distributions into one long vector.
    # The first half are Hypergeometric probabilities, the second half are Binomial probabilities.
    Probability = c(hyper_pmf, binom_pmf),
    
    # Create a label ("Hypergeometric" or "Binomial") for each probability.
    # rep() repeats the distribution names for each x-value.
    Distribution = rep(
      c("Hypergeometric (no replacement)", 
        "Binomial (with replacement)"), 
      each = length(x_vals)
    )
  )
  
  # --- Step 5. Create the comparison plot -------------------------------------
  
  ggplot(df, aes(x = x, y = Probability, fill = Distribution)) +
    
    # Draw side-by-side bars for each x (number of successes)
    geom_bar(stat = "identity", position = "dodge") +
    
    # Add title and axis labels to explain the parameters being compared
    labs(
      title = paste0("n = ", n, ",  N = ", N, ",  K ≈ ", K, ",  p = ", p),
      subtitle = "Comparing Hypergeometric vs Binomial Distributions",
      x = "x = Number of successes in sample",
      y = "Probability"
    ) +
    
    # Manually define colors for the two distributions
    scale_fill_manual(values = c(
      "Hypergeometric (no replacement)" = "red", 
      "Binomial (with replacement)" = "blue"
    )) +
    
    # Use a clean, minimalistic theme for readability
    theme_minimal(base_size = 11)
}

# --- Step 5. Generate and display all plots --------------------------
# lapply() runs the function for each population size
plots <- lapply(N_values, plot_one)

# Arrange all plots in a grid (2 columns)
grid.arrange(grobs = plots, ncol = 2)
