#--------------------------------------
# Setup ----
# We have five types of dice: 4, 6, 8, 12, 20 sided.
# There is a prior distribution of the quantity of each die.
# One die is chosen at random and rolled repeatedly.
# Our job is to figure out which type of die was chosen.

DICE = c(4, 6, 8, 12, 20) # Fixed for the entire studio
DICE_TYPES = c('D4', 'D6', 'D8', 'D12', 'D20')

#-------------------------------
# Problem 0: List hypotheses and outcomes. ----
# See the instructions for this studio.

# 0a: List hypotheses.
studio5_problem_0a = function() {
  cat("\n----------------------------------\n")
  cat("Problem 0a: List hypotheses.\n")
  
  # Do not change the above code.
  # ********* YOUR CODE BELOW HERE ***********
  DICE_CHANCES = rep('1/5',5)
  print(DICE_TYPES)
  print(DICE_CHANCES)
  
}


# 0b: List outcomes.
studio5_problem_0b = function() {
  cat("-----\n")
  cat("0b. List outcomes.\n")
  
  # Do not change the above code.
  # ********* YOUR CODE BELOW HERE ***********
  
  print("Numbers 1:20")
  
}


# 0c: Print likelihood table for one roll. ----
studio5_problem_0c = function() {
  cat("-----\n")
  cat("0c. Print likelihood table for one roll.\n")
  
  # Do not change the above code.
  # ********* YOUR CODE BELOW HERE ***********
  
  # Build likelihood table: 5 dice x 20 possible outcomes
  # First create the table with all 0s
  likelihood_table = matrix(0, nrow=5, ncol=20)
  rownames(likelihood_table) = DICE_TYPES
  colnames(likelihood_table) = 1:20
  
  # Make the probabilities (rows) for each die separately.
  # We could have done this in a loop
  likelihood_table[1,1:4] = 1/4    #4 sided die, row 1, elements 1 thru 4
  likelihood_table[2,1:6] = 1/6    #6 sided die, row 2, elements 1 thru 6
  likelihood_table[3,1:8] = 1/8    #8 sided die, row 3, elements 1 thru 8
  likelihood_table[4,1:12] = 1/12  #12 sided die, row 4, elements 1 thru 12
  likelihood_table[5,1:20] = 1/20  #20 sided die, row 5, elements 1 thru 20
  
  cat("The rows in the table are hypotheses; the columns are outcomes. The table is printed out below.\n")
  print(likelihood_table, digits=3)
  
}

studio5_problem_0a()
studio5_problem_0b()
studio5_problem_0c()