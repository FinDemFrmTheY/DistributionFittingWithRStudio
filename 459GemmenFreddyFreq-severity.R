setwd("C:/Users/fredd/OneDrive/Documents/Downloads")
#Math 459 Project
library(numDeriv)
library(MASS)
library(pscl)
library(lmtest)
library(mgcv)

#Presentation Notes:
#start slides with summary statistics
#subset to remove 0's
#parameter estimations after fitting a model
#

#Read in data
d <- read.csv("SwedishMotorInsurance.csv")
head(d)
dim(d)
summary(d)

#subset of data that removes all claims = 0
d_subset <- subset(d,Payment>0,Claims>0)
d_subset$severity <- d_subset$Payment / d_subset$Claims
#Create sample and divide it into training and testing data
set.seed(42)  # For reproducibility
samp <- sample(nrow(d), 0.7 * nrow(d), replace=FALSE)
train <- d[samp, ]
valid <- d[-samp, ]
head(train)
head(valid)

###################################################################################################
# Frequency Model (Poisson Regression)
freq_model_pois <- glm(Claims ~ factor(Kilometres) + factor(Zone) + factor(Bonus) + factor(Make) + Insured, data = train, poisson(link = "log"))

#frequency model for quasipoisson
freq_model_quaspois <- glm(Claims ~ factor(Kilometres) + factor(Zone) + factor(Bonus) + factor(Make) + Insured, data = train, quasipoisson(link = "log"))

#model for gaussian
freq_model_gaus <- glm(Claims ~ factor(Kilometres) + factor(Zone) + factor(Bonus) + factor(Make) + Insured, data = train, gaussian(link = "identity"))

# Fit a GLM for geometric distribution using negative binomial family
freq_model_geom <- glm(Claims ~ factor(Kilometres) + factor(Zone) + factor(Bonus) + factor(Make) + Insured, data = train, family = negative.binomial(theta = 1, link = "log"))

#predictions
predictions <- predict(freq_model_pois, newdata=d_subset, type="response")
predictions

predictions2 <- predict(freq_model_gaus, newdata=d_subset, type="response")
predictions2

predictions3 <- predict(freq_model_geom, new_data=d_subset, type="response")
predictions3

hist(d_subset$Claims)
hist(predictions)
hist(predictions2)
hist(predictions3)

#frequency model gamma
#freq_model_gamma <- glm(Claims ~ factor(Kilometres) + factor(Zone) + factor(Bonus) + factor(Make) + Insured, data = d_subset, family = inverse.gaussian(link = "1/mu^2"))
 
# Frequency Model (Binomial)
#freq_model_pois <- glm(Claims ~ factor(Kilometres) + factor(Zone) + factor(Bonus) + factor(Make) + Insured, data = train, family = binomial(link = 'logit'))

#Frequency Negative Binomial
#freq_model_negbin <- glm(Claims ~ factor(Kilometres) + factor(Zone) + factor(Bonus) + factor(Make) + Insured, data = train, family = Gamma(link = 'inverse'))
#######################################################################################################
#COMPARING THE FREQUENCY MODELS:

#AIC/BIC METHOD: unsure how good this comparison is
# Calculate AIC for each model
aic <- AIC(freq_model_quaspois, freq_model_gaus, freq_model_geom)

# Calculate BIC for each model
bic <- BIC(freq_model_quaspois, freq_model_gaus, freq_model_geom)

# Print AIC and BIC for each model
print(aic)
print(bic)



#PLOTTING METHOD:
par(mfrow = c(2, 2)) # Set up a 2x2 grid for plots

# Diagnostic plots for Quasi-Poisson model
plot(freq_model_quaspois)

# Diagnostic plots for Gaussian model
plot(freq_model_gaus)

# Diagnostic plots for Geometric model
plot(freq_model_geom)



#LIKLIHOOD RATIO METHOD:
# Perform likelihood ratio test between Poisson and Quasi-Poisson models
lr_test_pois_quaspois <- lrtest(freq_model_pois, freq_model_quaspois)

# Perform likelihood ratio test between Poisson and Geometric models
lr_test_pois_geom <- lrtest(freq_model_pois, freq_model_geom)

# Print the likelihood ratio test results
print(lr_test_pois_quaspois)
print(lr_test_pois_geom)

#######################################################################################################
#SEVERITY MODELLING:
#Gamma
gamma_severity_model <- glm(severity ~ factor(Kilometres) + factor(Zone) + factor(Bonus) + factor(Make) + log(Insured) ,data = d_subset, family=Gamma(link = "log"))
summary(gamma_severity_model)
#Gaussian
guassian_severity_model <- glm(severity ~ factor(Kilometres) + factor(Zone) + factor(Bonus) + factor(Make) + log(Insured), data=d_subset, family=gaussian(link = "log"))
summary(guassian_severity_model)
#Poisson
poisson_severity_model <- glm(severity ~ factor(Kilometres) + factor(Zone) + factor(Bonus) + factor(Make) + log(Insured) ,data = d_subset, family=poisson(link = "log"))
summary(poisson_severity_model)

#predictions
predictions <- predict(gamma_severity_model, newdata=d_subset, type="response")
predictions

predictions2 <- predict(guassian_severity_model, newdata=d_subset, type="response")
predictions2

predictions3 <- predict(poisson_severity_model, new_data=d_subset, type="response")
predictions3

#Plotting severity
#Gamma
plot(d_subset$severity,predictions,
     xlab = "Observed Severity", ylab = "Predicted Severity",
     main = "Observed vs. Predicted (Gamma Model)")

#Gaussian
plot(d_subset$severity,predictions2,
     xlab = "Observed Severity", ylab = "Predicted Severity",
     main = "Observed vs. Predicted (Gaussian Model)")

#Poisson
plot(d_subset$severity,predictions3,
     xlab = "Observed Severity", ylab = "Predicted Severity",
     main = "Observed vs. Predicted (Poisson Model)")

hist(d_subset$severity)
hist(predictions)
hist(predictions2)
hist(predictions3)


aic <- AIC(poisson_severity_model, gamma_severity_model, guassian_severity_model)

# Calculate BIC for each model
bic <- BIC(poisson_severity_model, gamma_severity_model, guassian_severity_model)

# Print AIC and BIC for each model
print(aic)
print(bic)
#They all look the same
#######################################################################################################
#KS TESTS SEVERITY
# Gamma Model
gamma_resid <- resid(gamma_severity_model)
ks_gamma <- ks.test(gamma_resid, "pnorm")

# Gaussian Model
gaussian_resid <- resid(guassian_severity_model)
ks_gaussian <- ks.test(gaussian_resid, "pnorm")

# Poisson Model
poisson_resid <- resid(poisson_severity_model)
ks_poisson <- ks.test(poisson_resid, "pnorm")

plot(predictions, predictions2)
points(predictions, prediction, col="green")
#######################################################################################################
#RANDOM NOTES:

#######################################################################################################
# Generate predicted values for training data
train$pred_poisson <- predict(freq_model, newdata=train, type="response")
plot(train$Claims, train$pred_poisson, 
     xlab = "Observed Claims", ylab = "Predicted Claims (Poisson)",
     main = "Observed vs. Predicted (Poisson Model)")
abline(0, 1, col = "red")
#legend("topleft", legend = c("Perfect Fit"), col = c("red"), lty = 1)
summary(freq_model)

#Frequency Negative Binomial
#freq_model <- glm(Claims ~ factor(Kilometres) + factor(Zone) + factor(Bonus) + factor(Make) + Insured, data = train, family = Gamma(link = 'inverse'))

freq_model <- glm(Claims ~ factor(Kilometres) + factor(Zone) + factor(Bonus) + factor(Make) + Insured, data = train, family = Gamma(link = 'log'))


#KS TESTING FOR SEVERITY MODELS

#0inflated poisson
freq_model_zip <- zeroinfl(Claims ~ Kilometres + Zone + Bonus + Make + Insured, 
                           data = train, dist = "poisson")

# Severity Model (LogNormal Regression)
sev_model_lognorm <- glm(Payment ~ Kilometres + Zone + Bonus + Make + Insured, 
                       data = train, family = inverse.gaussian(link = "log"))

# Generate predicted values for training data
train$pred_lognorm <- predict(sev_model_lognorm, newdata = train, type = "response")
# Plot Observed vs. Predicted for Gamma Model
plot(train$Payment, train$pred_lognorm, 
     xlab = "Observed Payment", ylab = "Predicted Payment (Gamma)",
     main = "Observed vs. Predicted (Gamma Model)")
abline(0, 1, col = "red")
#legend("topleft", legend = c("Perfect Fit"), col = c("red"), lty = 1)

summary(freq_model)
summary(freq_model_nb)


#severity model for lognormal regression
sev_model_lognorm <- glm(Payment ~ log(Insured), data=train, family=gaussian(link="log"), start=start_values)
summary(sev_model_lognorm)

train$pred_lognorm <- predict(sev_model_lognorm, newdata = train, type = "response")
# Plot Observed vs. Predicted for Lognormal Model
plot(train$Payment, train$pred_lognorm, 
     xlab = "Observed Claims", ylab = "Predicted Claims (Lognormal)",
     main = "Observed vs. Predicted (Lognormal Model)")
abline(0, 1, col = "red")

# Determine insurance rate for each policyholder using models
train$expected_claims <- predict(freq_model, newdata=train, type="response")
train$expected_payment <- predict(sev_model, newdata=train, type="response")
train$rate <- train$expected_payment / train$expected_claims

# Predictions on validation sample
test$expected_claims <- predict(freq_model, newdata=test, type="response")
test$expected_payment <- predict(sev_model, newdata=test, type="response")
test$rate <- test$expected_payment / test$expected_claims

# Calculate deviances for both models
deviance_gamma <- sev_model$deviance
deviance_lognorm <- sev_model_lognorm$deviance

# Calculate degrees of freedom for the chi-squared test
df_gamma <- sev_model$df.residual
df_lognorm <- sev_model_lognorm$df.residual

# Calculate the difference in deviances and degrees of freedom
delta_deviance <- deviance_lognorm - deviance_gamma
delta_df <- df_lognorm - df_gamma

# Perform likelihood ratio test
lr_test <- pchisq(delta_deviance, delta_df, lower.tail = FALSE)
print(lr_test)

plot(test$Insured, fitted(sev_model), xlab = "Observed", ylab = "Predicted",
     main = "Gamma Regression: Observed vs. Predicted")

plot(dsub$y, fitted(sev_model_lognorm), xlab = "Observed", ylab = "Predicted",
     main = "Log-Normal Regression: Observed vs. Predicted")

# exponential.
expo <- function(theta) {
  liks <- dexp(y, rate=1/theta, log=TRUE)
  return(-sum(liks))
}

#Gamma Regression
gamreg <- function(x){
  shape = params[1]
  growth = params[2]
  liklis = dgamma(model$yi, shape=shape, rate = growth)
  return(-sum(liklis))
}

#Copula Model
copmod <- function(param) {
  u1 <- pgamma(y1, shape=shape1, scale=scale1)
  u2 <- pgamma(y2, shape=shape2, scale=scale2)
  lik <- dCopula(cbind(u1,u2), normalCopula(param), log=TRUE)
  return(-sum(lik))
}

#negative log-likelihood function.
negloglik <- function(param) { 
  b0 <- param[1]
  b1 <- param[2]
  lambda <- exp(b0 + log(d$Insured) * b1)
  loglik <- dpois(d$Claims, lambda=lambda, log=TRUE)
  return(-sum(loglik))
}



y <- d$Claims
y2 <- d$Payment

initial_guess <- c(0, 1)  # Initial guess for the parameters
expofit <- optim(initial_guess, expo, lower = c(0, Inf), method = "BFGS")
negloglikfit <- optim(initial_guess, negloglik, lower = c(-Inf, Inf), method = "BFGS")
copmodfit <- optim(initial_guess, copmod, lower = c(-Inf, Inf), method = "BFGS")
gamregfit <- optim(initial_guess, gamreg, d = d, lower = c(-Inf, Inf), method = "BFGS")

#KS TESTING FOR SEVERITY MODELS
#KS-test Gamma
ktestgamma <- ks.test(d_subset$severity,predictions)
ktestgamma

#KS-test Gaussian
ktestguassian <- ks.test(d_subset$severity,predictions2)
ktestguassian

#KS-test Poisson
ktestpoisson <- ks.test(d_subset$severity,predictions3)
ktestpoisson

