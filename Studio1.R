start_time <- Sys.time() #track time start
ndays_in_year <- 365
npeople <- 100
ntrials <- 100000

probabilities <- numeric(npeople) #vector of decimals

for (people in 1:npeople) {
  match <- 0
  
  for (i in 1:ntrials) {
    dates <- sample(ndays_in_year, people, replace = TRUE)
    
    if (anyDuplicated(dates) > 0) { #faster way instead of checking if jth index in array w/ jth removed
      match <- match + 1
    }
  }
  
  probabilities[people] <- match / ntrials #enters the prob w/ specific (and increasing) # of ppl
}

plot(
  1:npeople, #1 to 100, x axis (ind var)
  probabilities, #y axis (dep var)
  type = "l", #lines, p for points, b for both, h for histogram vertical
  xlab = "Number of people", #xlabel
  ylab = "Estimated probability of a shared birthday", #ylabel
  main = "Probability of a Shared Birthday" #mainlabel
)

print("am done now") #for testing large cases that take a while
end_time <- Sys.time() #track end
print(end_time - start_time)

