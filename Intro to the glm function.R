### ECON 484 Lab 3
### Intro to the glm function

#### Before you start ####
rm(list=ls())  # clear all objects in the environment
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))  # set directory to the location of the current script

#### Load and browse data ####
library(ISLR2)
?Smarket
View(Smarket)
attach(Smarket)
names(Smarket)
dim(Smarket)
summary(Smarket)

class(Direction)
contrasts(Direction)  # dummy encoding

pairs(Smarket)
cor(Smarket[, -9])

boxplot(Today~Direction)  # distinct boxplots
# Today can perfectly "predict" Direction. Using it as a predictor will cause errors.

boxplot(Lag1~Direction)  # no obvious difference
boxplot(Lag2~Direction)  # no obvious difference
boxplot(Lag3~Direction)  # no obvious difference
boxplot(Volume~Direction)

#### Fit a logistic regression model to predict Direction using Lag1-Lag5 and Volume ####
?glm

# "family = binomial" in glm gives a logistic regression
glm.fits <- glm(Direction ~ Lag1 + Lag2 + Lag3 + Lag4 + Lag5 + Volume, family = binomial)  # no need for "data = Smarket" since we attached the data
summary(glm.fits)
# If the market had a positive return yesterday, is it more/less likely to go up today? - less likely
# Recall that the log odds ratio = beta_0 + x_i^T %*% beta_1.

# Extract only the model coefficients
coef(glm.fits)

# Extract only the p-values
summary(glm.fits)$coef[, c(1,4)]

# Extract only the significant model coefficients
summ <- as.data.frame(summary(glm.fits)$coef)
summ[summ$`Pr(>|z|)`<0.1,]  # no significant coefficients at the 0.1 significance level
summ[summ$`Pr(>|z|)`<0.15,]

# Generate the predicted probabilities
glm.probs <- predict(glm.fits, type = "response")  # predicted probabilities for the training set
glm.probs[1:10]

# From the predicted probabilities, generate the predicted outcomes
glm.pred <- rep("Down", nrow(Smarket))
glm.pred[glm.probs > 0.5] <- "Up"
glm.pred[1:10]

# Compute the misclassification rate, or training error
1 - mean(glm.pred == Direction)  # training error = 0.4784
table(glm.pred, Direction)
(457+141) / nrow(Smarket)  # an alternative way

# If all data points are included in the training set, we don't know how the model will perform on any "unforeseen" data points. 


#### Split the Smarket data to training & test sets based on Year to obtain the test error ####
train <- (Year < 2005)
Smarket.2005 <- Smarket[!train, ]  # or, Smarket.2005 <- Smarket[Year==2005, ]
dim(Smarket.2005)
Direction.2005 <- Direction[!train]  # true test outcomes

# Original model
glm.fits <- glm(Direction ~ Lag1 + Lag2 + Lag3 + Lag4 + Lag5 + Volume, data = Smarket, family = binomial, subset = train)

glm.fits <- glm(Direction ~ Lag1 + Lag2 + Lag3 + Lag4 + Lag5 + Volume, data = Smarket[train,], family = binomial)

glm.probs <- predict(glm.fits, Smarket.2005, type = "response")
glm.pred <- rep("Down", nrow(Smarket.2005))
glm.pred[glm.probs > 0.5] <- "Up"
1 - mean(glm.pred == Direction.2005)  # test error = 0.5198 (worse than random guessing)
table(glm.pred, Direction.2005)
(34 + 97) / nrow(Smarket.2005)

# Try removing some of the unhelpful variables
glm.fits <- glm(Direction ~ Lag1 + Lag2, data = Smarket, family = binomial, subset = train)
glm.probs <- predict(glm.fits, Smarket.2005, type = "response")
glm.pred <- rep("Down", nrow(Smarket.2005))
glm.pred[glm.probs > 0.5] <- "Up"
1 - mean(glm.pred == Direction.2005)  # test error = 0.4405, so a simpler model may lead to a lower test error
table(glm.pred, Direction.2005)
(76 + 35) / nrow(Smarket.2005)

# User-specified test data points
predict(glm.fits, newdata = data.frame(Lag1 = c(1.2, 1.5), Lag2 = c(1.1, -0.8)), type = "response")


#### Can also randomly partition the data into training & test sets ####
set.seed(123)  # for reproducible results
train <- sample(1:nrow(Smarket), 0.8*nrow(Smarket), replace = FALSE)
Smarket.test <- Smarket[-train,]
Direction.test <- Direction[-train]

glm.fits <- glm(Direction ~ Lag1 + Lag2, data = Smarket[train,], family = binomial)
glm.probs <- predict(glm.fits, Smarket.test, type = "response")
glm.pred <- rep("Down", nrow(Smarket.test))
glm.pred[glm.probs > 0.5] <- "Up"
1 - mean(glm.pred == Direction.test)  # test error = 0.4405, so a simpler model may lead to a lower test error
table(glm.pred, Direction.test)
(9 + 109) / nrow(Smarket.test)
