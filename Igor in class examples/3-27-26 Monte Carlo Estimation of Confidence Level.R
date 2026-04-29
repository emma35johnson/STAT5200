# X1, X2 are a random sample from N(0,1)
# We want to estimate E|X1-X2|
m <- 1000
g <- numeric(m)
for (i in 1:m) {
  x <- rnorm(2)
  g[i] <- abs(x[1]-x[2])
}
est <- mean(g)
est
# For the reference, the exact value is 2/sqrt(pi)
2/sqrt(pi)
# Let us see what the satndard error is
se <- sqrt(((g-mean(g))^2)/(m-1))
se
se <- sqrt(sum((g-mean(g))^2)/(m-1))
se
# Example 7.4
# We are interested in N(0, 2^2)
# Estimating the upper bound on the variance
m <- 20
alpha <- 0.05
x <- rnorm(m, mean=0, sd=2)
UCL <- (m-1)*var(x)/qchisq(alpha, df=m-1)
UCL
# Let us repeat this experiment 1000 times and see how many times the confidence interval captures the true variance
set.seed(777)
n <- 20
alpha <- 0.05
UCL <- replicate (1000, expr = {
  x <- rnorm(n, mean=0, sd=2)
  (n-1) * var(x) / qchisq(alpha, df=n-1)
} )
sum(UCL > 4)
mean(UCL > 4)
