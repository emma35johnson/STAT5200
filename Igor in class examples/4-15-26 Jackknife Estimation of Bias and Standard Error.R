# Jackknife estimation of bias
# Examples 8.5, 8.6
data(patch, package="bootstrap")
n <- nrow(patch)
patch
y <- patch$y
z <- patch$z
# Need the estimate from the full observed sample
theta.hat <- mean(y)/mean(z)
theta.hat
# Compute the jackknife replicates by leaving one out at a time
theta.jack <- numeric(n)
for (i in 1:n) {
  theta.jack[i] <- mean(y[-i]) / mean(z[-i])
}
bias <- (n-1)*(mean(theta.jack) - theta.hat)
bias
# Let usestimate the satndard error as well
se <- sqrt((n-1)/n * sum((theta.jack - mean(theta.jack))^2))
se
# What if a statistic is not smooth?
# Let's do the median on this dataset
med.hat <- median(y/z)
y/z
med.hat
med.jack <- numeric(8)
for (i in 1:n) {
  med.jack[i] <- median(y[-i] / z[-i])
}
med.jack
