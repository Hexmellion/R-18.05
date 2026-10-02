#--------------------------------------
# Problem 2: Gambling game ----
# See the problem 2 part of the instructions for this studio.
#
# Summary: You play a gambling game using an unfair coin.
#    You will toss it 10 times and count the number of heads.
#    The amount you win or lose on k heads is given by $k^2 - 7k$
#
# 2a. Plot the payoff function. ----
# See the problem 2a part of the instructions for this studio.
#
# Summary: Plot the function k^2 - 7k vs. k
#
# See  the test-answers file for the output of test calls to this function
studio2_problem_2a = function() {
  cat("\n----------------------------------\n")
  cat("2a. Plot payoff.\n")
  
  # Arguments:
  #   None
  
  ntosses = 10 # This number is fixed by the rules of the game.
  
  # Do not change the above code.
  # ********* YOUR CODE BELOW HERE ***********
  
  outcomes = 0:ntosses  # You can get 0 to ntosses heads in a game
  payoff = outcomes^2 - 7*outcomes
  # pch=19 tells plot to use solid circles
  cat('Parameters:', 'ntosses =', ntosses, '\n')
  cat("See plot for 2a", '\n')
  
  plot(outcomes, payoff, pch=19, col="red", type="b") #type = b for both lines and points, pch = plot char, 19= large filled circle  
  
  
  
  
  
  cat("See plot for 2a", '\n')
}










# 2b. Is it a good bet: exact computation ----
# See the problem 2b part of the instructions for this studio.
#
# Summary: Assume pheads = 0.6. Is it a good bet? Make an exact computation in R. (You have to decide what to compute.)
#
# See  the test-answers file for the output of test calls to this function
studio2_problem_2b = function() {
  cat("-----\n")
  cat("2b. Exact computation.\n")

  
  phead = 0.6
  ntosses = 10
  exact_value = 0  # Should hold the exact value of what you computed.
  what_I_computed = "Redefine this below with your answer"
  bet_quality = "is or is not good bet" # redefine this below
  
  # Do not change the above code.
  # ********* YOUR CODE BELOW HERE ***********
  
  what_I_computed = "expected payoff"
  outcomes = 0:ntosses
  payoff = outcomes^2 - 7*outcomes
  

  outcome_probabilities = dbinom(outcomes, ntosses, phead) #vector of probabilities
  
  exact_value = sum(outcome_probabilities*payoff) #weighted sum
  
  if (exact_value <= 0) {
    bet_quality = "is not good bet"
  } else {
    bet_quality = "is a good bet"
  }
  
  
  # These cat statements print out your answer
  cat('Parameters:', 'ntosses =', ntosses, ', phead =', phead, '\n')
  cat("I used R to compute", what_I_computed, "\n")
  cat("The exact value is", exact_value, "\n")
  cat("This", bet_quality, "\n")
}










# 2c. Is it a good bet: simulation with rbinom ----
# See the problem 2c part of the instructions for this studio.
#
# Summary: Assume pheads = 0.6. Is it a good bet? Simulate the average payoff to decide.
#
# See  the test-answers file for the output of test calls to this function
studio2_problem_2c = function(ntrials) {
  cat("-----\n")
  cat("2c. Simulated expected payoff.\n")
  
  # Arguments:
  
  ntrials = 100000
  phead = 0.6
  ntosses = 10
  simulated_average_payoff = 0
  payouts <- numeric(ntrials)
  
  # Do not change the above code.
  # ********* YOUR CODE BELOW HERE ***********

  #for (trial in 1:ntrials){
  #  rolls <- rbinom(ntosses,1,phead)
  #  nheads <- sum(rolls[rolls==1]) 
  #  payouts[trial] <- nheads^2-7*nheads #index trial of payouts is the payout of this trial
    
  #}
  
  trials = rbinom(ntrials, ntosses, phead)
  payoffs = trials^2 - 7*trials
  
  simulated_average_payoff = mean(payouts)
  
  
  
  
  
  #This will print your simulated value
  cat('Parameters:', 'ntosses =', ntosses, ', phead =', phead, ', ntrials =', ntrials, '\n')
  cat("The simulated average payoff is", simulated_average_payoff, "\n")
}









studio2_problem_2a()
studio2_problem_2b()
studio2_problem_2c()