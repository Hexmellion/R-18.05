ndays_in_year = 365
npeople=10
ntrials=500
match=0
dates<-vector(mode="numeric",length=0) #empty num vec
for (i in 1:ntrials){ #1 indexing
  dates=(sample(ndays_in_year, npeople, replace=TRUE)) #vec dates = sample of size npeople from ndays
  for (j in 1:npeople){
    if (dates[j] %in% dates[-j]){ #checks if j index of dates is in dates with the j index removes (the date is a recurring value)
      match<-match+1
    }
  }
  
}
print(match)


