# Load the data set
d <- read.csv("SwedishMotorInsurance.csv")
head(d)

# Assume the Poisson distribution and utilize the log-linear model
# for the Poisson lambda
lik <- function(params) {
  beta_0 <- params[1]
  beta_1 <- params[2]
  lambda <- exp(beta_0 + log(d$Insured) * beta_1)
  liks <- dpois(d$Claims, lambda=lambda, log=TRUE)
  return(-sum(liks))
}

# Optimize likelihood to find best estimates for parameters B0 and B1
op <- nlminb(c(0,0), lik, lower=c(-Inf,-Inf))

# Define estimated parameters from optimization function
beta_0_hat <- op$par[1]
beta_1_hat <- op$par[2]

# Display
beta_0_hat
beta_1_hat

# Load library to solve for variance
library(numDeriv)
info <- hessian(lik, op$par)

# Calculate standard error from hessian matrix
std_err <- sqrt(diag(solve(info)))

# Calculate the 95% confidence intervals for the parameters
# where 1.96 is the percentile point from the standard normal distribution
# and c(-1,1) creates a vector for both values of the interval
CI_beta_0 <- beta_0_hat + c(-1,1) * 1.96 * std_err[1]
CI_beta_1 <- beta_1_hat + c(-1,1) * 1.96 * std_err[2]
CI_beta_0
CI_beta_1