data <- read.csv('SwedishMotorInsurance.csv')
head(data)
nrow(data)
ncol(data)
#data is size 7 x 2182

#at some point make a split with your data for training and testing
#make some summary tables
#make some figures
#at the end use the graph that makes the line the one closest to 45degreees or 1:1 is the best fit

#checking
#head(data)


likli <- function(x){
  shape = params[1]
  growth = params[2]
  liklis = dgamma(model$yi, shape=shape, rate = growth)
  return(-sum(liklis))
}

