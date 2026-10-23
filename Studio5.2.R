studio5_problem_2 = function(prior, nrolls, plot_individual_posteriors=FALSE) {
  cat("-----\n")
  
  # Arguments:
  #  prior = prior probilities for the type of die use to generate data
  #  nrolls = number of rolls to simulate
  #  plot_individual_posteriors = whether or not to make individual bar charts
  
  # For this problem force the chosen die to be 8-sided
  DICE = c(4, 6, 8, 12, 20)
  random_die = sample(DICE, size=1)

  data_rolls = sample(1:random_die, size=nrolls, replace=TRUE)
  for (i in 1:nrolls){
    if(data_rolls[i] == 1){
      data_rolls[i]=1
    }
    else{
      data_rolls[i]=0
    }
  }
  print(data_rolls)
  cat('The initial prior is\n')
  print(prior, digits=6)
  cat('nrolls =', nrolls, '\n')
  
  # Build likelihood table: 5 dice x 2 possible outcomes
  # First create the table with all 0s
  likelihood_table = matrix(0, nrow=5, ncol=2)
  rownames(likelihood_table) = DICE_TYPES
  colnames(likelihood_table) = c('0', '1')
  
  likelihood_table[1,] = c(3/4, 1/4)  #4 sided die
  likelihood_table[2,] = c(5/6, 1/6)  #6 sided die
  likelihood_table[3,] = c(7/8, 1/8)  #8 sided die
  likelihood_table[4,] = c(11/12, 1/12)  #12 sided die
  likelihood_table[5,] = c(19/20, 1/20)  #20 sided die

  print("---Censored likelihood table: ---")
  print(likelihood_table, digits=2)
  
  # Initialize matrix whose jth column will store the posterior distribution after updating the jth roll. We will use this to make a nifty stacked bar plot at the end
  posterior_mat<-matrix(NA, nrow=length(DICE), ncol=nrolls )
  
  #set the first prior
  prior.jroll = prior
  
  # Go throught the updata process for each roll
  for (jroll in 1:nrolls) {
    x.jroll = data_rolls[jroll]
    
    likelihood_column = x.jroll+1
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



prior <-  c(0.2, 0.2, 0.2, 0.2, 0.2)
#prior <- c(0.001, 0.001, 0.001, 0.001, 0.996)
#prior <- c(0,0,0,0,1)
studio5_problem_2(prior,500)
