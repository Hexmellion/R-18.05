#---------------------------
# Problem 1: Cauchy distribution

# 1a. Formula for Cauchy pdf
studio6_problem_1a = function() {
  cat("\n----------------------------------\n")
  cat("Problem 1a. Formula for Cauchy pdf\n")
  
  
  # Do not change the above code.
  # ********* YOUR CODE HERE ***********
  
  cat("1a. PUT THE FORMULA f(x | theta) FOR THE CAUCHY DISTRIBUTION HERE.
      Formula: (pi(1+(x-theta )^2))^-1
      \n")
}


# Problem 1b: Plot pdfs
studio6_problem_1b = function() {
  cat("-----\n")
  cat("1b. Plot pdf of Cauchy and standard normal\n")
  
  
  # Do not change the above code.
  # ********* YOUR CODE HERE ***********
  
  loc = 0
  scale = 1
  range_min = -5
  range_max = 5
  
  # Compute values of the Cauchy and normal densities
  x = seq(range_min, range_max, 0.01)
  cauchy_pdf = dcauchy(x, location=loc, scale=scale)
  std_norm_pdf = dnorm(x,0,1)
  
  # Plot thes pdfs
  plot_title = "1b. Cauchy (blue) and standard normal (orange) pdfs"
  plot(x, std_norm_pdf, type='l', col='orange', xlab='x',ylab='pdf', main=plot_title)
  lines(x, cauchy_pdf, col='blue')
  abline(h=0)
  
  cat("1b. See plots\n")
  
  
  cat("1b. See plots\n")
}

# Problem 1c: Explain fat tails
studio6_problem_1c = function() {
  cat("-----\n")
  cat("1c. Explain fat tails\n")
  
  
  # Do not change the above code.
  # ********* YOUR CODE HERE ***********
  
  cat("1c. polynomial decay instead of exponential like normal")
}

# Problem 1d: Average of Cauchy
studio6_problem_1d = function() {
  cat("-----\n")
  cat("1d. Average of Cauchy distributions\n")
  
  # Be sure the working directory is set to source file location
  # No code to write. Just run this code
  source('mit18_05_s22_studio6_problem_1d.r')
  
  
  # Do not change the above code.
  # ********* YOUR CODE HERE ***********
  
  cat("Notice that averaging the Cauchy distribution does not change the spread of the histogram. Averaging does not help us estimate the location of the pdf!\n")
}

studio6_problem_1b()
