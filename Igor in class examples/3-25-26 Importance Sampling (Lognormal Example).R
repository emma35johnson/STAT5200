# Lognormal Example from class
# Define f(x), g(x), phi(x) first
f <- function(x) 1/x/sqrt(2*pi)*exp(-(log(x))^2/2)
g <- function(x) sqrt(x^2+1)
fg <- function(x) f(x)*g(x)
# Truncated Cauchy pdf
phi <- function(x) 2/pi/(1+x^2)
# I will do the basic MC estimator first
# Generating the sample out of a lognormal pdf
set.seed(777)
m <- 10000
x <- rlnorm(m)
theta.hat1 <- mean(g(x))
theta.hat1
# Let's checkout the exact value of the integral using integrate(.)
integrate(fg, 0, Inf)
# Now, doing the importance sampling estimator
y <- tan(pi/2*runif(m))
theta.hat2 <- mean(g(y)*f(y)/phi(y))
theta.hat2
# If we look at the graphs, does the Cauchy pdf have a heavier tail than
lognormal?
  x1 <- seq(0, 10, 0.1)
plot(x1, f(x1))
plot(x1, f(x1), pch=20)
points(x1, phi(x1), col=2, pch=20)
# Let us compare the variances of the two estimators
n <- 10000
MC1 <- MC2 <- numeric(n)
# Computing the variances
for (i in 1:n){
  x <- rlnorm(m)
  MC1[i] <- mean(g(x))
  y <- tan(pi/2*runif(m))
  MC2[i] <- mean(g(y)*f(y)/phi(y))
}
var(MC1)
var(MC2)
# The estimated reduction in variance
(var(MC1) - var(MC2))/ var(MC1)
# Let us look at the theoretical variances
g2f <- function(x) (g(x))^2*f(x)
integrate(g2f, 0, Inf)$value - 2.08117^2
g2f2_phi <- function(x) (g(x))^2*(f(x))^2/phi(x)
integrate(g2f2_phi, 0, Inf)$value - 2.08117^2
# With the adjustments for sample sizes
(integrate(g2f, 0, Inf)$value - 2.08117^2) / m
(integrate(g2f2_phi, 0, Inf)$value - 2.08117^2) / m
# Let us try to add antithetic variables to the sampling
# Trying an antithetic variate approach now
n <- 10000
MC2 <- MC3 <- numeric(n)
# Computing the variances
for (i in 1:n){
  y <- tan(pi/2*runif(m))
  MC2[i] <- mean(g(y)*f(y)/phi(y))
  u <- runif(m/2)
  z <- c(tan(pi/2*u), tan(pi/2*(1-u)))
  MC3[i] <- mean(g(z)*f(z)/phi(z))
}
var(MC2)
var(MC3)
# Compared to the original importance sampling estimator,
# the reduction in variance is
(var(MC2) - var(MC3))/var(MC2)
