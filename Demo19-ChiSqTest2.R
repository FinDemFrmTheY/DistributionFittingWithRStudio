setwd("C:/Users/fredd/OneDrive/Documents/Downloads")
d <- read.csv("SwedishMotorInsurance.csv")

head(d)

set.seed(1)
samp <- 1:floor(nrow(d)*0.9)
train <- d[samp,]
test <- d[-samp,]

model1 <- glm(Claims ~ log(Insured), data=train, family=poisson(link="log"))
summary(model1)

model2 <- glm(Claims ~ log(Insured) + factor(Zone), 
              data=train, family=poisson(link="log"))
summary(model2)

# Chi-Square Test
test$Cat <- cut(test$Claims, breaks=c(-Inf,1,3,5,7,9,Inf))
test$Cat1 <- cut(predict(model1, test, "response"), breaks=c(-Inf,1,3,5,7,9,Inf))
test$Cat2 <- cut(predict(model2, test, "response"), breaks=c(-Inf,1,3,5,7,9,Inf))

table(test$Cat)
table(test$Cat1)
table(test$Cat2)

my1 <- sum((table(test$Cat) - table(test$Cat1))^2 / table(test$Cat1)) # 99.09334
my2 <- sum((table(test$Cat) - table(test$Cat2))^2 / table(test$Cat2)) # 49.79077

my1 # 42.97359
my2 # 16.98445

# Use chisq.test routine. 
library(stats)

# help(chisq.test)

probs1 <- as.numeric(table(test$Cat1)) / sum(as.numeric(table(test$Cat1)))
probs2 <- as.numeric(table(test$Cat2)) / sum(as.numeric(table(test$Cat2)))
chisq.test(as.numeric(table(test$Cat)), p=probs1) # 42.974
chisq.test(as.numeric(table(test$Cat)), p=probs2) # 16.984

pchisq(my1,length(probs1)-1,lower.tail=FALSE) # 3.740906e-08
pchisq(my2,length(probs1)-1,lower.tail=FALSE) # 0.004529386

#and use R^2 value from comparisons onto the testing data


