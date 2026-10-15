#---------------------------------
# Problem 1: Barto and Axel simulated covariance and correlation. ----
# See the instructions for this studio.

# 1a: Simulated covariance and correlation.
studio4_problem_1a = function(n_together, n_Barto_alone, ntrials) {
  cat("\n----------------------------------\n")
  cat("Problem 1a. Barto and Axel simulated covariance and correlation.\n")
  
  # Arguments:
  #   n_together = number of games Axel and Barto play together
  #   n_Barto_alone = number of games Barto plays after playing with Axel
  #   ntrials = number of trials to run in one simulation.
  
  # Do not change the above code.
  # ********* YOUR CODE BELOW HERE ***********
  
  one_bet_values = c(1, -1) #c() = join these values into vector
  one_bet_probs = c(18/38, 20/38)
  
  x = sample(one_bet_values, ntrials*n_together,replace=TRUE, prob=one_bet_probs)
  together_data = matrix(x, ncol=ntrials)
  
  x = sample(one_bet_values, ntrials*n_Barto_alone,replace=TRUE, prob=one_bet_probs)
  alone_data = matrix(x, ncol=ntrials)
  
  # We use colSums to total Axel and Barto's winnings for each trial
  Axel_winnings = colSums(together_data)
  Barto_winnings = Axel_winnings + colSums(alone_data)
  
  # Now we use mean(), var(), cov(), cor() to compute the sample statistics asked for.
  Axel_sample_mean = mean(Axel_winnings)
  Barto_sample_mean = mean(Barto_winnings)
  Axel_sample_var = var(Axel_winnings)
  Barto_sample_var = var(Barto_winnings)
  AB_sample_cov = cov(Axel_winnings, Barto_winnings)
  AB_sample_cor = cor(Axel_winnings, Barto_winnings)
  
  #------
  # Use the cat statements below to print your results. You will need to insert your variables names where indicated.
  cat("For n_together =", n_together, " and n_Barto_alone =", n_Barto_alone, "we have\n")
  cat("Axel's sample mean is", Axel_sample_mean, '\n')
  cat("Barto's sample mean is", Barto_sample_mean, '\n')
  cat("Axel's sample variance is", Axel_sample_var, '\n')
  cat("Barto's sample variance is", Barto_sample_var, '\n')
  cat("Their sample covariance is", AB_sample_cov, '\n')
  cat("Their sample correlation is", AB_sample_cor, '\n')
}


# 1b. Print your description of what happens as n_Barto_alone increases
studio4_problem_1b = function() {
  cat("-----\n")
  cat("1b. Describe behavior as n_Barto_alone increases\n")
  
  # Do not change the above code.
  # ********* YOUR CODE BELOW HERE ***********
  
  cat('As n_Barto_alone increases, the covariance, same \n')
  cat('As n_Barto_alone increases, the correlation, goes to 0 as std dev of smth goes way up \n')
}




studio4_problem_1a(100,500,100000)
#studio4_problem_1b()