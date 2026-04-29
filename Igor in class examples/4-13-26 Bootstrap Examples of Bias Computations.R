# Load the dataset without connecting the full library
data(patch, package = "bootstrap")
patch
B <- 2000
theta.b <- numeric(B)
theta.hat <- mean(patch$y) / mean(patch$z)
theta.hat
i <- sample(1:n, size = n, replace = TRUE)
y <- patch$y[i]
z <- patch$z[i]
i
n <- nrow(patch)
B <- 2000
theta.b <- numeric(B)
theta.hat <- mean(patch$y) / mean(patch$z)
theta.hat
i <- sample(1:n, size = n, replace = TRUE)
y <- patch$y[i]
z <- patch$z[i]
i
y
z
for (b in 1:B) {
  i <- sample(1:n, size = n, replace = TRUE)
  y <- patch$y[i]
  z <- patch$z[i]
  theta.b[b] <- mean(y) / mean(z)
}
bias <- mean(theta.b) - theta.hat
se <- sd(theta.b)
print(list(est = theta.hat, bias = bias, se = se, cv = bias/se))
hist(theta.b)
# Findong the bias for Example 8.2
library(bootstrap)
print(cor(law$LSAT, law$GPA))
print(cor(law82$LSAT, law82$GPA))
# Set up the bootstrap
B <- 200         # number of replicates
n <- nrow(law)   # sample size
R <- numeric(B)
# Bootstrap estimate of standard error of R
set.seed(7)
for (b in 1:B) {
  # randomply select the indices
  i <- sample(1:n, size=n, replace=TRUE)
  LSAT <- law$LSAT[i]# i is the vector of indices
  GPA <- law$GPA[i]
  R[b] <- cor(LSAT, GPA)
}
# output
print(se.R <- sd(R))
hist(R, prob=TRUE)
sd(R)
# To find, the bias a much larger B is needed
B <- 10000
set.seed(7)
for (b in 1:B) {
  # randomply select the indices
  i <- sample(1:n, size=n, replace=TRUE)
  LSAT <- law$LSAT[i]# i is the vector of indices
  GPA <- law$GPA[i]
  R[b] <- cor(LSAT, GPA)
}
sd(R)
mean(R)
# bias <- mean(R) - theta.hat
mean(R) - cor(law$LSAT, law$GPA)
# No correction is needed; |bias|/se < 0.25
# However, if I were to correct for bias,
# I would go with 0.7705426 - (-0.005832)
0.7705426 - (-0.005832)
