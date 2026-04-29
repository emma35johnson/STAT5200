# Let us try a few confidence intervals for the patch ratio statistic
# Example 8.9
# We need to run the bootstrap first
data(patch, package = "bootstrap")
y <- patch$y
z <- patch$z
theta.hat <- mean(y) / mean(z)
B <- 2000
n <- length(y)
theta.b <- numeric(B)
for (i in 1:B) {
  ind <- sample(1:n, n, replace=TRUE)
  theta.b[i] <- mean(y[ind]) / mean(z[ind])
}
alpha <- c(0.025, 0.975)
# theta.b contains the bbotstrap replicates
hist(theta.b)
# Let us do the normal interval first
# QUantiles of the normal pdf
qnorm(alpha)
theta.hat - rev(qnorm(alpha)) * sd(theta.b)
# Basic interval
2*theta.hat - quantile(theta.b, rev(alpha), type=1)
? quantile
# Percentile interval
# percentile
print(quantile(theta.b, alpha, type=6))
