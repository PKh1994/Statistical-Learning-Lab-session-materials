### ECON 484 Lab 2
### R basics

#### Before you start ####
rm(list=ls())  # clear all objects in the environment
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))  # set directory to the location of the current script, useful when you are reading files in the same folder

#### 1. Vectors ####
# Create vectors of arbitrary numbers or characters, find out length, class, sum, mean, min, sd...
a <- c(1,5,6,8)
b <- c('a','b','c')
summary(a)
sum(a)
class(a)
class(b)
length(a)
length(b)
sd(a)

# Vector addition & concatenation, scalar multiplication, dot product, search for an element
c <- c(2,3,9,0)
a+c
2*a
a*c
a %*% c
which(a==5)

a <- c(1,5,6,8)
which(a==5)[1]  # index of the first occurrence

which(a==min(a))

# Create vectors of certain patterns: consecutive, repetitive, equally-spaced
a <- 1:5  # useful for loop indices
for (i in 3:1) {
  print(b[i])
}

a <- rep(NA, 20)  # useful for vector initialization
a[2] <- 7

a <- seq(1,10,by=2)  # useful for grid construction

# Create vectors of random numbers, and "fix" the randomness
set.seed(123)
a <- rnorm(10)
b <- rexp(10)
c <- runif(10)

# Create random vectors x and e, and y=2*x+e. Plot y against x, find out the correlation and run a linear regression
x <- rexp(100)
e <- rnorm(100)
y <- 2*x+e
plot(x, y)
m <- lm(y~x)
summary(m)
abline(m)
cor(x,y)


#### 2. Matrices ####
# Create matrices by col/row, check dimensions
A <- matrix(c(1:9),nrow=3,ncol=3)
B <- matrix(c(1:9),nrow=3,ncol=3,byrow = T)
dim(A)
nrow(A)
ncol(A)

# Compute matrix transpose and inverse, then verify transpose and inverse
A_t <- t(A)
t(A_t)==A
A_inv <- solve(A)
C <- matrix(c(2,3,7,4,9,0,2,4,1),3,3)
C_inv <- solve(C)
all.equal(C_inv %*% C, diag(3))

# Select/de-select some rows/cols from a matrix
A[c(1,2),c(2,3)]
A[c(1,2),]
A[-1,]


#### 3. User-defined functions ####
# Write a function that generates n coin flip outcomes ("H"/"T") from a (possibly biased) coin
biased_coin <- function(n, p_head=0.5) {
  rand <- rbinom(n, 1, p_head)
  results <- rep("T", n)
  results[rand==1] <- "H"
  return(results)
}


#### 4. Load a data set ####
# Load the Auto data set from the ISLR2 library
# install.packages("ISLR2")  # run this if you haven't installed ISLR2
library(ISLR2)
View(Auto)

# Check for dimensions and NA entries
dim(Auto)
any(is.na(Auto))
na.omit(Auto)

# Print column names
names(Auto)

# Any qualitative variables? 
attach(Auto)
plot(cylinders, mpg)
cylinders <- as.factor(cylinders)
plot(cylinders, mpg)
boxplot(mpg~cylinders)

# Subset data by some criteria
sub <- subset(Auto, horsepower>mean(horsepower))
sub <- Auto[c(horsepower>mean(horsepower)),]
sub <- Auto[c(weight>mean(weight)+2*sd(weight)),]

# Create a new variable "color" and add it to Auto
Auto$color <- rep(c('red','green','white','black'),nrow(Auto)/4)

# Create side-by-side boxplots of mpg against cylinder
boxplot(mpg~cylinders)

# Create histograms of mpg, estimate and plot local densities
hist(mpg)
hist(mpg, breaks = 20)
hist(mpg, prob=T, breaks = 20)  # empirical densities
lines(density(mpg), lwd=2, col="blue")  # kernel density estimation

# Create a scatterplot for different pairs of variables, explore some of the correlations
pairs(Auto)  # error here because the last column "color" is not numeric
pairs(Auto[,c(1,3,4,5,6)],cex=0.5)  # can eyeball some of the correlations
cor(weight,mpg)

# Identify interesting points in a scatterplot
plot(horsepower, mpg)
identify(horsepower, mpg, name)  # can click the points you are interested in and then hit "finish" to obtain the index of those points

# Regress mpg on horsepower
m <- lm(mpg~horsepower)  # linear regression
summary(m)
plot(mpg~horsepower)
abline(m, col="red")
legend(170,40,legend="Linear",col = "red",lty = 1)

m <- lm(mpg~horsepower+I(horsepower^2))  # quadratic regression
summary(m)
pred <- predict(m)
idx <- sort(horsepower,index.return=T)$ix  # sort the points and return the indices for plotting the estimated model
plot(mpg~horsepower)
lines(horsepower[idx], pred[idx], col="red")  # quadratic model
legend(160,40,legend="Quadratic",col = "red",lty = 1)
