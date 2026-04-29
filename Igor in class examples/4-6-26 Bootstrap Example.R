# Observed sample
x <- c(2,2,1,1,5,4,4,3,1,2)
# We will estimate P(X < 2.3)
set.seed(123)
B <- 1000
probs.B <- numeric(B)
for (b in 1:B) {
  x.star <- sample(x, 10, replace=TRUE)
  probs.B[b] <- sum(x.star < 2.3) / 10
}
hist(probs.B)
mean(probs.B)
sd(probs.B)
# Let us compare this process with the sampling straight
# out of the Poisson(2) pmf
m <- 1000
probs <- numeric(m)
for (i in 1:m) {
  x0 <- rpois(10, 2)
  probs[i] <- sum(x0 < 2.3) / 10
}
hist(probs)
mean(probs)
# What is the true probability?
ppois(2.3, 2)
# What about the standard error?
sd(probs)
