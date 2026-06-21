
library(copula)
library(MASS)
library(numDeriv)

B <- 5000

set.seed(1)
uu <- rCopula(B, normalCopula(0.7))
y1 <- qgamma(uu[,1], shape=2, scale=100)
y2 <- qgamma(uu[,2], shape=3, scale=200)
plot(y1,y2)
head(cbind(y1,y2))

model1 <- glm(y1 ~ 1, family=Gamma(link="log"))
shape1 <- gamma.shape(model1)$alpha
scale1 <- exp(model1$coef)/ shape1

model2 <- glm(y2 ~ 1, family=Gamma(link="log"))
shape2 <- gamma.shape(model2)$alpha
scale2 <- exp(model2$coef) / shape2

likli <- function(x){
  shape = params[1]
  growth = params[2]
  liklis = dgamma(model$yi, shape=shape, rate = growth)
  return(-sum(liklis))
}

lik <- function(param) {
  u1 <- pgamma(y1, shape=shape1, scale=scale1)
  u2 <- pgamma(y2, shape=shape2, scale=scale2)
  lik <- dCopula(cbind(u1,u2), normalCopula(param), log=TRUE)
  return(-sum(lik))
}

op <- nlminb(0, lik, lower=-0.99, upper=0.99)
op$par


