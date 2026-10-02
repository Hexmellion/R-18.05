start_time <- Sys.time() # track time start

# Problem 3 (OPTIONAL): Derangement ----
# See the problem 3 part of the instructions for this studio.
#
# Summary: Use a simulation to estimate the probability of a derangenment for a permutation of n things.
#
# See  the test-answers file for the output of test calls to this function
studio2_problem_3 = function(n, ntrials) {
  cat("\n----------------------------------\n")
  cat("(OPTIONAL) Problem 3: Derangement.\n")
  
  # Arguments:
  #    n = number of objects being permuted
  #    ntrials = number of trials in simulation 
  
  estimated_probability = 0 # This is what we need to compute
  
  # Do not change the above code.
  # ********* YOUR CODE BELOW HERE ***********
  
  n <- 1000
  ntrials <- 1000000000
    
  x = 1:n
  nDerange = 0
  for (j in 1:ntrials) {
    y = sample(x,n) #s = number of people in their original seat
    
    s = sum(y == x) #sum those in their seats
    
    
    nDerange = nDerange + (s == 0) #add 1 if a derangement, 0 if not
  }
  estimated_probability = nDerange/ntrials
  
  
  #This will print your estimated probabilities
  cat('Parameters:', 'n =', n, '\n')
  cat("The estimated probability of derangement =", estimated_probability, '\n')
}

studio2_problem_3(n,ntrials)


end_time <- Sys.time() # track end
print(end_time - start_time)


