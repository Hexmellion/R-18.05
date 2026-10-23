#---------------------------
# Problem 1: Updating ----

DICE = c(4, 6, 8, 12, 20) # Fixed for the entire studio
DICE_TYPES = c('D4', 'D6', 'D8', 'D12', 'D20')

# 1a: Run studio5_sample_code_example_2.
studio5_problem_1a = function() {
  cat("\n----------------------------------\n")
  cat("Problem 1a. Run example 2.\n")
  
  # Nothing more to do.
  cat("Read the code and looked at the plots.\n")
}


# Problem 1b: Updates, bar plots, stacked bar plot.
studio5_problem_1b = function(prior, nrolls, plot_individual_posteriors=FALSE) {
  cat("-----\n")
  cat("1b. Updates, bar plots, stacked bar plot.\n")
  
  # Arguments:
  #  prior = prior probilities for the type of die use to generate data
  #  nrolls = number of rolls to simulate
  #  plot_individual_posteriors = whether or not to make individual bar charts
  
  # For this problem force the chosen die to be 8-sided
  random_die = 8
  data_rolls = sample(1:random_die, size=nrolls, replace=TRUE)
  
  cat('The initial prior is\n')
  print(prior, digits=4)
  cat('nrolls =', nrolls, '\n')
  
  # Do not change the above code.
  # ********* YOUR CODE BELOW HERE ***********
  
  # Build likelihood table: 5 dice x 20 possible outcomes
  # First create the table with all 0s
  likelihood_table = matrix(0, nrow=5, ncol=20)
  rownames(likelihood_table) = DICE_TYPES
  colnames(likelihood_table) = 1:20
  
  # Make the probabilities (rows) for each die separately.
  # We could have done this in a loop
  likelihood_table[1,1:4] = 1/4    #4 sided die
  likelihood_table[2,1:6] = 1/6    #6 sided die
  likelihood_table[3,1:8] = 1/8    #8 sided die
  likelihood_table[4,1:12] = 1/12  #12 sided die
  likelihood_table[5,1:20] = 1/20  #20 sided die
  
  #above is from problem0
  #rest is just like example 2...
  
  # Initialize matrix whose jth column will store the posterior distribution after updating the jth roll. We will use this to make a nifty stacked bar plot at the end
  posterior_mat<-matrix(NA, nrow=length(DICE), ncol=nrolls )
  
  #set the first prior
  prior.jroll = prior
  
  # Go throught the updata process for each roll
  for (jroll in 1:nrolls) {
    x.jroll = data_rolls[jroll]
    
    likelihood_column = x.jroll
    likelihood.jroll = likelihood_table[,likelihood_column] #it's the entire likelihood_column
    bayes_numerator.jroll = prior.jroll * likelihood.jroll #prior times likelihood
    posterior.jroll = bayes_numerator.jroll/sum(bayes_numerator.jroll) #prior times likelihood scaled down so whole thing adds to 1
    
    # store the posterior
    posterior_mat[,jroll] = posterior.jroll #the jroll th column of that matrix is posterior.jroll
    
    if (plot_individual_posteriors) {
      # Make the bar plot
      title = paste("1b. Posterior probabilities after roll ", jroll, ": roll =", x.jroll)
      barplot(posterior.jroll, col='orange', width=rep(0.1, 5), xlim=c(0, 5), space=3, names=DICE, main=title)
    }
    
    # Set the prior for the next roll
    prior.jroll = posterior.jroll
  }
  
  # stacked barplot of the prior/posterior distributions
  # as a function of the number of rolls
  # (cbind --column bind is a easy way to add columns to a matrix)
  all_probs = cbind(prior, posterior_mat)
  
  barplot(all_probs, names.arg=c("0(Prior)", c(1:nrolls)),
          col=rainbow(length(DICE)), border=NA, space=0)
  
  title(xlab="Number of Rolls")
  title("1b. Stacked Barplot of Posterior Probabilities")
  
  # Add a legend to the plot
  legend(0,1.1, legend=paste("D", DICE, sep=""), col=rainbow(length(DICE)), pch=15, horiz=TRUE, cex=0.8, bg='white', xpd=TRUE)
  
  final_posterior = matrix(posterior_mat[,nrolls], nrow=1)
  colnames(final_posterior) = DICE_TYPES
  cat('The final posterior is\n')
  print(final_posterior, digits=4)
  cat('The true type of the chosen die is', random_die, 'sided. This was given by prompt.\n')
  cat('See plots\n')
}


# Problem 1c: Compare and contrast. ----
studio5_problem_1c = function() {
  cat("-----\n")
  cat("1c. Compare and contrast.\n")
  
  # Do not change the above code.
  # ********* YOUR CODE HERE ***********
  print("For equal probabilities, the D8 dominates, especially towards larger # of rolls. For probabilities biased towards the D20, it is shown that the D8
        still dominates, and towards large roll #s, albeit to a lesser degree as D20 fills in the rest. This is because we know the D8 is used.
        D20 dominates the early # of rolls as the data is very biased and takes multiple trials to disprove.")
  
  
  cat("You need to put your answer here.\n")
}

# Problem 1d: Too certain a prior. ----
studio5_problem_1d = function() {
  cat("-----\n")
  cat("1d. Too certain a prior.\n")
  
  # Prior probability of D8 = 0
  prior = c(0.25, 0.25, 0, 0.25, 0.25)
  cat('Running studio5_problem_1b\n')
  studio5_problem_1b(prior, 20, FALSE)
  
  # Do not change the above code.
  # ********* YOUR CODE HERE ***********
  print("The prior is too biased and because D8's contributution is scaled by 0, the number of trials cannot change anything. ")
  
  cat("You should put your answer here\n")
}

#prior <-  c(0.2, 0.2, 0.2, 0.2, 0.2)
#prior <- c(0.001, 0.001, 0.001, 0.001, 0.996)
prior <- c(0,0,0,0,1)
studio5_problem_1b(prior,20)
