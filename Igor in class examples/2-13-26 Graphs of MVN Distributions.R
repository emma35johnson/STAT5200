# Graphs of MVN
library(mvtnorm)
Mu <- c(0, 0)
S <- matrix(c(2,-1,-1,2), ncol=2)
x <- rmvnorm(n=200, mean=Mu, sigma=S)
dim(x)
par(mar=c(2,2,1,1)) # defines the margins of plot area
plot(c(-5,5), c(-5,5), type="n")
points(x, pch=19, cex=0.5) # defines the symbols to be used
library(ellipse)
points(ellipse(S, centre=Mu, level=0.90), type="l", lty=1)
# Let us generate a sample from a mixture of two Gaussian pdfs
weights <- c(0.7, 0.3)
means <- c(1, 5)
? rnorm
sds <- c(1, 1) # The standard deviations
n <- 1000
u <- runif(n)
k <- 1*(u <= 0.7) + 2*(u>0.7)
k
x <- rnorm(n, means[k], sds[k])
hist(x, prob=TRUE)
# Let us graph the theoretical pdf as well
mixture <- function(x, weights, means, sds) {
  K <- length(weights)
  sum <- 0
  for (k in 1:K) {
    sum <- sum + weights[k]*dnorm(x, means[k], sds[k])
  }
  return(sum)
}
x1 <- seq(from=-3, to=7, by=0.01)
lines(x1, mixture(x1, weights, means, sds))
# Let's repeat for 3 components
weights <- c(0.7, 0.2, 0.1)
means <- c(1,3,5)
sds <- c(1,1,1)
n <- 100000
u <- runif(n)
k <- as.integer(1*(u<=0.7) + 2*((u>0.7) & (u<=0.9)) + 3*(u>0.9))
x <- rnorm(n, means[k], sds[k])
hist(x, prob=TRUE)
x1 <- seq(from=-3, to=7, by=0.01)
lines(x1, mixture(x1, weights, means, sds))
