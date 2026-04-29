# Estimating the N(0,1) cdf for x >0
# Let us do this for x=1.645
m <- 10000
x <- 1.645
u <- runif(m, min=0, max=x)
theta.hat <- mean(exp(-u^2/2)) * (x-0) /sqrt(2*pi)
cdf <- 0.5 + theta.hat
cdf
# The actual value
pnorm(1.645)
# We can wrap up the whole computation in a function
norm.cdf <- function(x, m) {
  if (x>=0) {
    u <- runif(m, min=0, max=x)
    theta.hat <- mean(exp(-u^2/2)) * x
    cdf <- 0.5 + theta.hat / sqrt(2*pi)
  } else {
    u <- runif(m, min=x, max=0)
    theta.hat <- mean(exp(-u^2/2)) * (-x)
    cdf <- 0.5 - theta.hat / sqrt(2*pi)
  }
  return(cdf)
}
set.seed(11)
x
norm.cdf(x, 10000)
norm.cdf(x, 1000000)
x <- 1.645
m <- 10000
z <- rnorm(m)
p <- mean(z < x)
p
cdf.prop <- function(x, z) {
  mean(z < x)
}
set.seed(11)
x <- seq(0.1, 2.5, length=10)
m <- 10000
z <- rnorm(m)
dim(x) <- length(x)
p <- apply(x, MARGIN = 1, FUN = cdf.prop, z=z)
Phi <- pnorm(x)
print(round(rbind(x, p, Phi), 3))