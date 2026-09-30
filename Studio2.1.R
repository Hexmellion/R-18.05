start_time <- Sys.time() # track time start


estimated_prob_equal_k <- 0
estimated_prob_less_or_equal_k <- 0

ntrials <- 1000000000
ntosses <- 1000
phead <- 0.5
k <- 500


studio2_problem_1a <- function(ntosses, phead, k, ntrials){
  
  # Generate ntrials simulated values of Y
  trials <- rbinom(ntrials, ntosses, phead)
  
  # Estimate P(Y = k)
  estimated_prob_equal_k <- sum(trials == k) / ntrials
  
  # Estimate P(Y <= k)
  estimated_prob_less_or_equal_k <- sum(trials <= k) / ntrials
  
  
  # These lines will print out your estimates
  cat('Function parameters:','ntosses =', ntosses,', phead =', phead,', k =', k,', ntrials =', ntrials, '\n')
  
  cat('Estimated probability: P(Y =', k, ') =',estimated_prob_equal_k, '\n')
  
  cat('Estimated probability: P(Y <=', k, ') =',estimated_prob_less_or_equal_k, '\n')
  
  exact_prob_equal_k = choose(ntosses, k)*phead^k*(1-phead)^(ntosses-k) #uses binom distribution formula
  
  cat('Function parameters:', 'ntosses =', ntosses, ', phead =', phead, ', k =', k, '\n')
  cat('Exact probability: P(Y =', k, ') =', exact_prob_equal_k, '\n')
}

 
studio2_problem_1a(ntosses, phead, k, ntrials) # func call


print("am done now")

end_time <- Sys.time() # track end
print(end_time - start_time)