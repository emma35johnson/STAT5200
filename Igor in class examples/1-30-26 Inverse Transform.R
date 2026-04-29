# Generating 1000 random variables from the pdf f(x)=3*x^2
n <- 1000
# Generate a vector of uniforms first
u <- runif(n)
# Applying the inverse transform
x <- u^(1/3)
hist(x)
hist(x, prob=TRUE)
# Let's plot the actual pdf on top of it
y <- seq(from=0, to=1, by=0.01)
lines(y, 3*y^2)
# Let us compare the sample mean to the theoretical mean
# The theoretical mean is 3/4
mean(x)
# Let us look at the quantiles as well.
# I would like to go at 10% steps
p <- seq(1, 10, 1)/10
p^(1/3)
p
# Now, the sample
quantile(x, p)
se <- sqrt(p*(1-p)/n/(3*(p^(1/3))^2)^2)
se
round(rbind(quantile(x, p), p^(1/3), se), 3)
