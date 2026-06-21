
# Illustrate the use of covariates.
d <- read.csv("Data/LGPIFDataSimple.csv")

# Show that the NB may be the optimal model
head(d)
plot(1:20, as.numeric(table(
  d$Frequency)[2:21] / table(d$Frequency)[1:20] * 1:20),
     xlab="k", ylab="k*ratio")

# Alternatively, you can compare the mean and the variance.
c(mean(d$Frequency),var(d$Frequency))


# Show the relationship between coverage and frequencies
plot(log(d$Coverage), log(d$Claim+1))
cor(d$Coverage, d$Claim, method="spearman")


# Split the sample
set.seed(1)
samp <- sample(1:nrow(d), size=nrow(d)*0.70, replace=FALSE)
train <- d[samp,]
test <- d[-samp,]

# Fit a basic NB model.
lik1 <- function(param) {
  mu <- exp(param[1])
  s <- exp(param[2])
  loglik <- dnbinom(train$Frequency, size=s, mu=mu, log=TRUE)
  return(-sum(loglik))
}

op1 <- nlminb(c(1,1), lik1)
exp(op1$par)


# Fit a regression model.
lik2 <- function(param) {
  b0 <- param[1]
  b1 <- param[2]
  s <- exp(param[3])
  mu <- exp(b0 + log(train$Coverage)*b1)
  loglik <- dnbinom(train$Frequency, size=s, mu=mu, log=TRUE)
  return(-sum(loglik))
}

op2 <- nlminb(c(1,1,1), lik2)
c(op2$par[1:2], exp(op2$par[3]))


# See how good the prediction is.
mu <- exp(op2$par[1] + log(test$Coverage)*op2$par[2])
plot(log(mu), log(test$Frequency))





