
#-------------------------
# Problem 2: Density histogram. ----
# See the problem 2 instructions for this studio.
# Summary: Make a density histogram of average of independent exponential data

# 2a. See the problem 2a instructions for this studio.
# Summary: Average samples from two independent exponential variables
# See the test answers file for the output of test calls to this function
studio3_problem_2a = function(rate, nsamples) {
  cat("\n----------------------------------\n")
  cat("Problem 2a: Density histogram\n")
  
  # Arguments:
  #   rate = rate parameter for an exponential distribution.
  #   nsamples = the size of the exponential sample
  
  # We will give you the bin_width to use in the histogram
  bin_width = 0.4
  
  # Do not change the above code.
  # ********* YOUR CODE BELOW HERE ***********
  data1 <- rexp(nsamples, rate)
  data2 <- rexp(nsamples, rate)
  avg <- (data1+data2)/2
  
  bins = seq(min(avg), max(avg)+bin_width, bin_width)
  hist(avg, breaks=bins, col='yellow', freq=FALSE)
  
  x_max = max(avg)
  x = seq(0, x_max, 0.01) #seq from 0 to xmax by .01
  y = dexp(x, rate) #pdf for exp
  lines(x, y, col='blue', lwd=2)
  
  
  
  
  cat('See plot\n')
}








# 2b. See the problem 2b instructions for this studio.
# Summary: Average samples from n independent exponential variables
# See the test answers file for the output of test calls to this function
studio3_problem_2b = function(rate, nsamples, n_to_average, bin_width) {
  cat("\n----------------------------------\n")
  cat("-----Problem 2b: Density histogram of average\n")
  
  # Arguments:
  #   rate = rate parameter for an exponential distribution.
  #   nsamples = the size of each exponential sample
  #   n_to_average = the number exponential samples to average
  #   bin_width = the width of the bins to use in the histogram  
  
  # mean and stdandard deviation of the average
  # of n exponential random variables
  mean_of_average = 1/rate  
  std_dev_of_average = (1/rate)/sqrt(n_to_average)
  
  # Do not change the above code.
  # ********* YOUR CODE BELOW HERE ***********
  
  avg <- numeric(nsamples)
  
  for(i in 1:n_to_average){
    avg <- avg+rexp(nsamples, rate)
    
  }
  avg <- avg/n_to_average
  
  bins = seq(min(avg), max(avg)+bin_width, bin_width)
  hist(avg, breaks=bins, col='yellow', freq=FALSE)
  
 
  
  
  # Now add the normal pdf  
  mu = mean_of_average
  sigma = std_dev_of_average
  x = mu + seq(-4*sigma, 4*sigma, 0.01)
  y = dnorm(x, mu, sigma)
  lines(x, y, col='blue', lwd=3)
  
  cat('See plot\n')
}


#studio3_problem_2a(1,10000)
studio3_problem_2b(1, 1000, 1, .5)