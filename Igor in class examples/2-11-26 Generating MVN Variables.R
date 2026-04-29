# Generating multivariate normal variables
set.seed(7)
n <- 1000
d <- 2
Z <- matrix(rnorm(n*d), nrow=n)
Mu <- c(3,1)
Sigma <- matrix(c(5,-2,-2,8), nrow=d)
# Command eigen(.) finds the eigenvectors and eigenvalues
eigen(Sigma)
L <- diag(c(eigen(Sigma)$values))
G <- eigen(Sigma)$vectors
L
G
sqrt.Sigma <- G%*%sqrt(L)%*%t(G)
X <- Z%*%sqrt.Sigma
X <- sweep(X, 2, Mu, "+")
plot(X, pch=19)
# Let's verify the numeric characteristics of the sample
apply(X, 2, mean)
var(X)
plot(X)
plot(X, pch=19)
plot(X, pch=19, cex=0.5)
# Let's try a larger sample
n <- 1000000
d <- 2
Z <- matrix(rnorm(n*d), nrow=n)
Mu <- c(3,1)
Sigma <- matrix(c(5,-2,-2,8), nrow=d)
L <- diag(c(eigen(Sigma)$values))
G <- eigen(Sigma)$vectors
sqrt.Sigma <- G%*%sqrt(L)%*%t(G)
X <- Z%*%sqrt.Sigma
X <- sweep(X, 2, Mu, "+")
plot(X, pch=19)
apply(X, 2, mean)
var(X)
n <- 100
d <- 3
Z <- matrix(rnorm(n*d), nrow=n)
Mu <- c(3,1,-2)
Sigma <- matrix(c(5,-2,2,-2,8,4,2,4,6), nrow=d)
L <- diag(c(eigen(Sigma)$values))# diagonal matrix of eigenvalues
G <- eigen(Sigma)$vectors# orthogonal matrix of eigenvectors
sqrt.Sigma <- G%*%sqrt(L)%*%t(G)
X <- Z%*%sqrt.Sigma
X <- sweep(X, 2, Mu, "+")
pairs(X, pch=19)
# Define a function to generate n beta(a,b) variables
mybeta <- function(n, a, b) {
  u <- rgamma(n, a, 1)
  v <- rgamma(n, b, 1)
  x <- u/(u+v)
  return(x)
}
y <- mybeta(1000, 5, 2)
hist(y)
system.time(mybeta(1000, 5, 2))
system.time(mybeta(100000, 5, 2))
system.time(mybeta(10000000, 5, 2))
