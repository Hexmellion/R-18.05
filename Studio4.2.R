

#-------------------------------------
# Problem 2: Simulated central limit theorem. ----
# This is cool and shouldn't take a lot of code.
studio4_problem_2 = function(n_bets_per_trial, ntrials) {
  cat("\n----------------------------------\n")
  cat("Problem 2. Simulated central limit theorem.\n")
  
  # Arguments:
  #   n_bets_per_trial = the number of bets in each trial
  #   n_trials = number of trials
  
  # Do not change the above code.
  # ********* YOUR CODE HERE ***********
  
  one_bet_values = c(1, -1)
  one_bet_probs = c(18/38, 20/38)
  
  trials = rep(0, ntrials)   #init the trials array that will hold the result of each trial

  for (i in 1:ntrials) {
    x = sample(one_bet_values, n_bets_per_trial,replace=TRUE, prob=one_bet_probs)
    trials[i] = sum(x)
  }
  
  # Let R choose the number of bins
  hist(trials, col='orange', freq=FALSE, main="2. Histogram of trials")
  
  # Add a graph of the correct normal pdf
  
  #compute the theoretical mean and variance of one bet
  one_bet_mean = sum(one_bet_probs*one_bet_values)
  one_bet_var = sum(one_bet_probs*(one_bet_values - one_bet_mean)^2)
  
  trial_mean = n_bets_per_trial*one_bet_mean
  trial_var = n_bets_per_trial*one_bet_var
  trial_sigma = sqrt(trial_var) # is std. dev
  
  #plot curve
  x = seq(min(trials), max(trials), 0.01)
  y = dnorm(x, trial_mean, trial_sigma) #pdf of norm
  lines(x, y, col='blue', lwd=2)
  
  #------
  cat('See plot\n')
}

studio4_problem_2(100,1000000)