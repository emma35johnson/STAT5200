
# Let's see how the pdf of beta(2,3) looks
x1 <- seq(from=0, to=1, by=0.001)
a <- 2
b <- 3

plot(x1, gamma(a+b)/gamma(a)/gamma(b) * x1^(a-1) * (1-x1)^(b-1))

# What c should I pick?
max(gamma(a+b)/gamma(a)/gamma(b) * x1^(a-1) * (1-x1)^(b-1))
# We will use c=2

# I am going to use the code that I had for the Cauchy example
# and change the pdfs and c

# Set the seed for reproducibility
set.seed(7)
n <- 1000
k <- 0 # counter of accepted variables
j <- 0 # total number of attempts made
x <- numeric(n)

while (k<n) {
  u <- runif(1)
  j <- j+1
  y <- runif(1) # generating a uniform variable
  if (u < gamma(5)/gamma(2)/gamma(3) * y*(1-y)^2/ 2) {
    # accepting the current value
    k <- k+1
    x[k] <- y
  }
}
j

hist(x)
hist(x, prob=TRUE)

p <- seq(1, 10, 1)/10
q <- qbeta(p, 2, 3)

# Now, the sample
q.hat <- quantile(x, p)
se <- sqrt(p*(1-p)/n/(dbeta(q.hat, 2, 3))^2)
round(rbind(q, q.hat, se), 3)


# Let us try Case 5 for generating normal variables
# Z1 = sqrt(-2*log(U))*cos(2*pi*V)
n <- 1000
u <- runif(n)
v <- runif(n)

z1 = sqrt(-2*log(u))*cos(2*pi*v)

hist(z1)

shapiro.test(z1)

z2 = sqrt(-2*log(u))*sin(2*pi*v)

plot(z1, z2)