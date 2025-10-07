# Function to validate numeric inputs
get_numeric_input <- function(prompt, is_positive = TRUE) {
  valid_input <- FALSE
  value <- NULL
  
  while (!valid_input) {
    input <- readline(prompt = prompt)  # Ask user for input
    
    # Convert the input to a numeric value
    value <- as.numeric(input)
    
    # Check if the input is a valid number
    if (is.na(value)) {
      cat("Invalid input. Please enter a valid number.\n")  # Error message for non-numeric input
    } 
    # Check if the number is positive (if is_positive is TRUE)
    else if (is_positive && value <= 0) {
      cat("")  # re-prompt 
    } 
    else {
      valid_input <- TRUE  # Valid input, break the loop
    }
  }
  
  return(value)
}

# Main program to collect user input with validation
cat("Welcome to the Random Variable Simulation!\n")

# Get valid user inputs for mean, standard deviation, and sample size
mean_input <- get_numeric_input("Enter the mean : ", is_positive = FALSE)  
sd_input <- get_numeric_input("Enter the standard deviation : ", is_positive = TRUE)  # Standard deviation > 0
num_samples_input <- get_numeric_input("Enter the number of samples to simulate : ", is_positive = TRUE)  # Number of samples > 0

# Function to simulate random variable and output the distribution summary
simulate_and_visualize <- function(mean_val, sd_val, num_samples) {
  
  # Step 1: Simulate random variable based on input mean and standard deviation
  simulated_data <- rnorm(num_samples, mean = mean_val, sd = sd_val)
  
  # Step 2: Calculate basic statistics like mean and standard deviation
  data_summary <- summary(simulated_data)
  
  # Step 3: Output the summary of the simulated data
  cat("\n--- Summary of the Simulated Data ---\n")
  cat("Number of samples:", num_samples, "\n")
  cat("Mean of the simulated data: ", round(mean(simulated_data), 2), "\n")
  cat("Standard Deviation of the simulated data: ", round(sd(simulated_data), 2), "\n")
  cat("Minimum Value: ", round(data_summary[1], 2), "\n")
  cat("1st Quartile: ", round(data_summary[2], 2), "\n")
  cat("Median (50th percentile): ", round(data_summary[3], 2), "\n")
  cat("Mean (calculated above): ", round(data_summary[4], 2), "\n")
  cat("3rd Quartile: ", round(data_summary[5], 2), "\n")
  cat("Maximum Value: ", round(data_summary[6], 2), "\n")
  
  # Step 4: Create the histogram and overlay normal distribution
  hist(simulated_data, 
       main = "Histogram of Simulated Data", 
       xlab = "Value", 
       ylab = "Frequency", 
       col = "lightblue", 
       border = "black", 
       probability = TRUE,  # This makes the histogram show probabilities rather than counts
       breaks = 20)  # You can adjust the number of bins with 'breaks'
  
  # Overlay a normal distribution curve
  curve(dnorm(x, mean = mean_val, sd = sd_val), 
        col = "red", 
        lwd = 2,  # Line width
        add = TRUE)
}

# Call the function to simulate the random variable and output the results
simulate_and_visualize(mean_input, sd_input, num_samples_input)
