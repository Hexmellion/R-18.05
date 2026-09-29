#1. Randomly pick npeople birthdays (repetitions allowed) from a list of ndays_in_year birthdays.
#2. Check if any 2 of the chosen birthdays are the same.
#3  Repeat the previous two steps ntrials times and keep count of the number of trials in which at least one match is found.
#4. Report the fraction of times at least one match was found

ndays_in_year <- 365
npeople <- 23
ntrials <- 300000
match <- 0

for (i in 1:ntrials) {
  dates <- sample(ndays_in_year, npeople, replace = TRUE) #sample(vector, how many to take, yes replace)
  
  for (j in 1:npeople) {
    if (dates[j] %in% dates[-j]) { # if jth index of dates is in dates with jth index taken out (there is a match)
      match <- match + 1
      break # no need to find how many matches
    }
  }
}

print(match / ntrials) #fraction form requested

#ans. for problem 2b (test values for lowest number of npeople for 50%): npeople = 23



