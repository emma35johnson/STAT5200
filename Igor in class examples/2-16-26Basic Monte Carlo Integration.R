# We will approximate an integral from 0 to 1 of the function exp(-x)
m <- 10000
u <- runif(m)
theta.hat <- mean(exp(-u))
theta.hat
# The exact value is
1-exp(-1)
# Let us now approximate an integral from 2 to 4 of the function exp(-x)
x <- runif(m, min=2, max=4)
theta.hat <- mean(exp(-x))
theta.hat
exp(-2) - exp(-4)
theta.hat <- mean(exp(-x)) * (4-2)
theta.hat
exp(-2) - exp(-4)
# Let us estimate the N(0, 1) cdf for x >0 first
# Let us do this for x=1.645
m <- 10000
x <- 1.645
u <- runif(m, min=0, max=x)
theta.hat <- mean(exp(-u^2/2)) * (x-0) /sqrt(2*pi)
cdf <- 0.5 + theta.hat
cdf
# The actual value
pnorm(1.645)
# Try it again
u <- runif(m, min=0, max=x)
theta.hat <- mean(exp(-u^2/2)) * (x-0) /sqrt(2*pi)
cdf <- 0.5 + theta.hat
cdf
