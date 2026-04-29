# Class example
set.seed(777)
m <- 10000
x <- runif(m)
theta.hat1 <- mean(x^2)
theta.hat1
# The antithetic variate estimator
u <- runif(m/2)
theta.hat2 <- mean((u^2+(1-u)^2)/2)
theta.hat2
# Computing the variances
MC1 <- MC2 <- numeric(10000)
# Computing the variances
for (i in 1:10000){
  MC1[i] <- mean((runif(m))^2)
  x <- runif(m/2)
  MC2[i] <- mean((x^2+(1-x)^2)/2)
}
var(MC1)
var(MC2)
# Let's compare them to the true values
# For m = 10000
4/(45*m)
1/(90*m)
# Estimated variance reduction
(var(MC1) - var(MC2))/var(MC1)
