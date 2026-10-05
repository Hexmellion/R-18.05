total=0
ntrials=10000
for (i in 1:ntrials){
  seq = rbinom(50, 1, .5)
  rle_out = rle(seq)
  max<-(max(rle_out$lengths[rle_out$values == 1])) #max of lengths of 1s in seq
  if(max>7){ #8 or >
    total<-total+1
    
  }
}
cat("prob of 8 or longer run in 50 flip: ", total/ntrials)