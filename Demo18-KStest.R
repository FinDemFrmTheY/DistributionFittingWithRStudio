
# Load the Lomax distribution library.
library(bayesmeta)

setwd("C:/Users/fredd/Downloads")

# Load the data.
d <- read.csv("midata_stt459d.csv")
hist(log(d$IndemnityAmount+1))
y <- subset(d,IndemnityAmount>0)$IndemnityAmount
hist(log(y+1))
head(d)

# Fit an exponential.
lik <- function(theta) {
  liks <- dexp(y, rate=1/theta, log=TRUE)
  return(-sum(liks))
}


# Perform a KS test
op <- nlminb(1, lik, lower=0.000001)
op$par
Fn <- ecdf(y)(y)
Fx <- pexp(y, rate=1/op$par)
ks.test(Fn, Fx)

# Fit a 2-parameter Pareto distribution.
lik2 <- function(param) {
  shape <- param[1]
  scale <- param[2]
  liks <- dlomax(y, shape=shape, scale=scale, log=TRUE)
  return(-sum(liks))
}


# Perform a KS test.
op2 <- nlminb(c(1,1), lik2, lower=c(0.0001,0.0001))
op2$par
Fx2 <- plomax(y, shape=op2$par[1], scale=op2$par[2])
ks.test(Fn, Fx2)


# Graphical comparison of the fits.
plot(Fn, Fx)
points(Fn, Fx2, col="green")

