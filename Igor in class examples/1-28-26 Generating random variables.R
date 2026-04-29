# Generate a vector of 10 uniform variables
n <- 10
runif(n)
# Try 1000
n <- 1000
u <- runif(n)
# Does the sample look uniform?
hist(u)
hist(u, prob=TRUE)
# Generating a matrix of variables
# Make this matrix 3x4
A <- matrix(runif(3*4), nrow=3,ncol=4)
A
A
# R has various generators
? rgamma
# Let's work with a normal distribution
# Let's find P(Z < = 2.08)
pnorm(2.08)
pnorm(2.08, mean=0, sd=1)
# Let's find the 90th percentile
qnorm(0.9)
qnorm(0.1, lower.tail=FALSE)
1 - qnorm(0.1)
# Can redefine the mean and st. dev
qnorm(0.9, mean=100, sd=10)
# Some examples of the 'sample' command
# A set of integers between 0 and 9. We will draw 3 of them
0:9
sample(0:9, size=3)
sample(0:9, size=3)
sample(0:9, size=3)
# Setting the seed is a good idea to make the results reproducible
set.seed(981)
sample(0:9, size=3)
set.seed(981)
sample(0:9, size=3)
# Generate a sample of 10 Bernoulli variables
sample(0:1, size=10, replace=TRUE)
# You can generate a permutation if you drop the 'size' parameter
sample(0:9)
sample(letters)
# Sample from a multinomial distribution
x <- sample(1:3, size=100, replace=TRUE, prob=c(0.2,0.3,0.5))
x
table(x)