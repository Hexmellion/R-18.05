# 1a. Frequency histogram 
# See the problem 1a instructions for this studio.
# Summary: Make a frequency histogram of simulated exponential data
# See the test answers file for the output of test calls to this function
studio3_problem_1a = function(rate, nsamples) {
  cat("\n----------------------------------\n")
  cat("1a. Frequency histogram\n")
  
  # Arguments:
  #rate   rate parameter for an exponential distribution.
  #nsamples  the size of the sample to use for the histogram
  
  
  # We will give you the bin_width to use in the histogram
  bin_width = 0.001
  
  data = rexp(nsamples, rate) #random exp
  bins = seq(min(data), max(data)+bin_width, bin_width) #seq from min to max+width by width
  hist(data, breaks=bins, col='yellow', freq=TRUE)
  
  cat('See plot\n')
}

# Problem 1b: Density histogram ----
# See the problem 1b instructions for this studio.
# Summary: Make a density histogram of simulated exponential data
#          Add a graph of the pdf of exp(rate) to your plot
# See the test answers file for the output of test calls to this function
studio3_problem_1b = function(rate, nsamples) {
  cat("-----\nProblem 1b: Density histogram\n")
  
  # Arguments:
  #   rate = rate parameter for an exponential distribution.
  #   nsamples = the size of the sample to use for the histogram
  
  # We will give you the bin_width to use in the histogram
  bin_width = 0.5
  
  # Do not change the above code.
  # ********* YOUR CODE BELOW HERE ***********
  
  
  data = rexp(nsamples, rate)
  bins = seq(min(data), max(data)+bin_width, bin_width)
  hist(data, breaks=bins, col='yellow', freq=FALSE)
  
  x_max = max(data)
  x = seq(0, x_max, 0.01) #seq from 0 to xmax by .01
  y = dexp(x, rate) #pdf for exp
  lines(x, y, col='blue', lwd=2)
  
  cat('See plot\n')
}









#studio3_problem_1a(1,1000000)
studio3_problem_1b(.1,1000000)

